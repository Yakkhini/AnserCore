/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import chisel3._
import chisel3.util._

class RoutedCredit(d: CHIParams, ownerBits: Int) extends Bundle {
  val owner     = UInt(ownerBits.W)
  val pCrdGrant = new chi.CHIRSP(d)
}

/** Associative retry/credit ownership. An unmatched early pCrdGrant must not prevent other issuers' matching credits
  * from making forward progress.
  */
class RetryOwnerCtl(d: CHIParams, p: CacheParams, mmioEntries: Int = 1) extends Module {
  require(mmioEntries > 0 && (mmioEntries & (mmioEntries - 1)) == 0, "MMIO owner count must be a power of two")
  private val cacheOwnerBits = p.mshrBits + p.sliceBits
  private val cacheEntries   = 1 << cacheOwnerBits
  private val mmioLocalBits  = math.max(1, log2Ceil(mmioEntries))
  private val entries        = cacheEntries + mmioEntries
  private val ownerBits      = math.max(1, log2Ceil(entries))
  require(d.txnIdBits > ownerBits, "downstream TxnID must separate Cacheable and MMIO owners")
  val io                     = IO(new Bundle {
    val retry       = Input(Valid(new chi.CHIRSP(d)))
    val pCrdGrant   = Flipped(Decoupled(new chi.CHIRSP(d)))
    val routed      = Decoupled(new RoutedCredit(d, ownerBits))
    val ownerCount  = Output(UInt(Widths.index(entries + 1).W))
    val creditCount = Output(UInt(Widths.index(entries + 1).W))
  })
  val valid                  = RegInit(VecInit(Seq.fill(entries)(false.B)))
  val source                 = RegInit(VecInit(Seq.fill(entries)(0.U(d.nodeIdBits.W))))
  val kind                   = RegInit(VecInit(Seq.fill(entries)(0.U(4.W))))
  val creditValid            = RegInit(VecInit(Seq.fill(entries)(false.B)))
  val credits                = Reg(Vec(entries, new chi.CHIRSP(d)))
  io.ownerCount  := PopCount(valid)
  io.creditCount := PopCount(creditValid)
  val ownerMatches   = (0 until entries).map(g =>
    VecInit((0 until entries).map(i => valid(i) && source(i) === credits(g).srcID && kind(i) === credits(g).pCrdType))
  )
  val candidates     = VecInit((0 until entries).map(g => creditValid(g) && ownerMatches(g).asUInt.orR))
  val held           = RegInit(false.B)
  val heldOwner      = RegInit(0.U(ownerBits.W))
  val heldCredit     = RegInit(0.U(ownerBits.W))
  val selectedCredit = Mux(held, heldCredit, PriorityEncoder(candidates))
  val candidateOwner = VecInit(ownerMatches.map(m => PriorityEncoder(m)))
  val owner          = Mux(held, heldOwner, candidateOwner(selectedCredit))
  io.routed.valid                := held || candidates.asUInt.orR
  io.routed.bits.owner           := owner
  io.routed.bits.pCrdGrant       := credits(selectedCredit)
  io.routed.bits.pCrdGrant.txnID := owner

  val freeCredits = VecInit(
    (0 until entries).map(g =>
      !creditValid(g) ||
        io.routed.fire && selectedCredit === g.U
    )
  )
  val creditAlloc = PriorityEncoder(freeCredits)
  io.pCrdGrant.ready := freeCredits.asUInt.orR
  when(io.routed.valid && !io.routed.ready) {
    held       := true.B
    heldOwner  := owner
    heldCredit := selectedCredit
  }
  when(io.routed.fire) {
    valid(owner)                := false.B
    creditValid(selectedCredit) := false.B
    held                        := false.B
  }
  when(io.pCrdGrant.fire) {
    creditValid(creditAlloc) := true.B
    credits(creditAlloc)     := io.pCrdGrant.bits
  }
  when(io.retry.valid) {
    val mmio      = CompactCHIIdLayout.mmioValid(io.retry.bits.txnID, d.txnIdBits, mmioLocalBits)
    val cacheable = io.retry.bits.txnID < cacheEntries.U &&
      io.retry.bits.txnID(p.mshrBits - 1, 0) < p.mshrCount.U
    val id        = Mux(
      mmio,
      cacheEntries.U(ownerBits.W) +
        io.retry.bits.txnID(mmioLocalBits - 1, 0),
      io.retry.bits.txnID(cacheOwnerBits - 1, 0),
    )
    assert(mmio || cacheable, "RetryAck owner has an invalid Cacheable/MMIO ID")
    assert(!valid(id) || io.routed.fire && owner === id, "duplicate RetryAck context")
    valid(id)  := true.B
    source(id) := io.retry.bits.srcID
    kind(id)   := io.retry.bits.pCrdType
  }
  when(io.pCrdGrant.valid) {
    assert(io.pCrdGrant.bits.opcode === DownstreamResponseOpcode.PCrdGrant, "non-credit response in credit pool")
  }
  assert(!held || creditValid(heldCredit) && valid(heldOwner), "held credit lost its reservation")
}
