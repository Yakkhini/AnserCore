// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.icache

import chisel3._
import chisel3.util._
import utils.ReplacementPolicy

class ICache extends ICacheModule {
  class ICacheIO extends ICacheBundle {
    val fencei = Input(Bool())
    val flush  = Input(Bool())
    val lookup = Flipped(new ICacheLookupIO)
    val fetch  = Flipped(new ICacheFetchIO)
    val l2     = new ICacheL2IO
  }
  val io = IO(new ICacheIO)
  val array    = Module(new ICacheArray)
  val mshrUnit = Module(new ICacheMissUnit)

  array.io.fencei           := io.fencei
  mshrUnit.io.flush         := io.flush
  io.l2                     <> mshrUnit.io.l2
  mshrUnit.io.lookupProbe   <> io.lookup.mshrProbe
  mshrUnit.io.fetchProbe    <> io.fetch.mshrProbe
  mshrUnit.io.alloc.valid   := io.lookup.mshrAlloc.valid
  mshrUnit.io.alloc.bits    := io.lookup.mshrAlloc.bits
  io.lookup.mshrAlloc.ready := mshrUnit.io.alloc.ready

  // PLRU and LRU keep state per set. Random replacement shares state across sets and skips hit updates.
  val replacers = if (perSetReplacement) {
    Seq.fill(numSets)(ReplacementPolicy(replacement, numWays))
  } else {
    Seq(ReplacementPolicy(replacement, numWays))
  }

  val replaceWayTable = if (perSetReplacement) Some(VecInit(replacers.map(_.getReplaceWayOH))) else None
  val globalWayOH     = if (perSetReplacement) None else Some(replacers.head.getReplaceWayOH)

  def replaceWayOH(setIdx: UInt): UInt =
    if (perSetReplacement) replaceWayTable.get(setIdx) else globalWayOH.get

  // The array arbitrates separate lookup and fetch read ports.
  array.io.lookupTagRead.req.valid := io.lookup.s0TagRead.valid
  array.io.lookupTagRead.req.bits  := io.lookup.s0TagRead.bits
  io.lookup.s0TagRead.ready        := array.io.lookupTagRead.req.ready

  array.io.fetchDataRead.req.valid := io.fetch.req.valid
  array.io.fetchDataRead.req.bits  := io.fetch.req.bits
  io.fetch.req.ready               := array.io.fetchDataRead.req.ready

  // Refill S0 issues the tag row read and latches setIdx on the handshake.
  val s0RefillSet   = mshrUnit.io.refill.req.bits.refillInfo.setIdx
  val s0RefillFire  = array.io.refillTagRead.req.fire
  val s1RefillValid = RegNext(s0RefillFire, false.B)
  val s1RefillSet   = RegEnable(s0RefillSet, s0RefillFire)
  array.io.refillTagRead.req.valid := mshrUnit.io.refill.req.valid && !s1RefillValid
  array.io.refillTagRead.req.bits  := s0RefillSet

  // Refill S1 replaces the target way in the tag row. The MSHR holds the way, tag and data until the write completes.
  val refillWay    = mshrUnit.io.refill.req.bits.refillInfo.wayMask
  val s1RefillTags = WireInit(array.io.refillTagRead.resp)
  for (way <- 0 until numWays) {
    when(refillWay(way)) {
      s1RefillTags(way).valid := true.B
      s1RefillTags(way).tag   := mshrUnit.io.refill.req.bits.pTag
    }
  }
  mshrUnit.io.refill.req.ready := s1RefillValid
  val s1RefillFire = mshrUnit.io.refill.req.fire
  array.io.refillTagWrite.valid        := s1RefillFire
  array.io.refillTagWrite.bits.setIdx  := s1RefillSet
  array.io.refillTagWrite.bits.tags    := s1RefillTags
  array.io.refillDataWrite.valid       := s1RefillFire
  array.io.refillDataWrite.bits.setIdx := s1RefillSet
  array.io.refillDataWrite.bits.wayOH  := refillWay
  array.io.refillDataWrite.bits.data   := mshrUnit.io.refill.req.bits.data

  // S1 bypasses a same-set refill into the tag response and holds the result across a stall.
  val s1TagRespValid = RegNext(io.lookup.s0TagRead.fire, false.B)
  val s1HeldTags     = Reg(Vec(numWays, new ICacheTagEntry))
  val s1TagWriteHit  = s1RefillFire && s1RefillSet === io.lookup.s1SetIdx
  val s1Tags         = Mux(
    s1TagWriteHit,
    s1RefillTags,
    Mux(s1TagRespValid, array.io.lookupTagRead.resp, s1HeldTags),
  )
  when(!io.lookup.s1Fire && (s1TagRespValid || s1TagWriteHit)) {
    s1HeldTags := s1Tags
  }

  // S2 returns the tag row to lookup and selects the fetch window with s2FetchWayOH.
  val s2HeldTags    = Reg(Vec(numWays, new ICacheTagEntry))
  // S2 uses a ready refill to resolve a redirect. A flush in the same cycle cancels the write.
  val s2TagWriteHit = s1RefillValid && s1RefillSet === io.lookup.s2SetIdx
  when(io.lookup.s1Fire) {
    s2HeldTags := s1Tags
  }.elsewhen(s2TagWriteHit) {
    s2HeldTags := s1RefillTags
  }
  io.lookup.s2Tags := Mux(s2TagWriteHit, s1RefillTags, s2HeldTags)

  def fetchRefillWays(req: ICacheDataReadReq): UInt =
    Mux(s1RefillValid && req.setIdx === s1RefillSet, refillWay & req.readWayMask, 0.U)

  def fetchRefillWindow(offset: UInt): Vec[UInt] = {
    val bitOffset = offset << log2Ceil(MinInstBytes * 8)
    (mshrUnit.io.refill.req.bits.data >> bitOffset).asTypeOf(io.fetch.s2Inst)
  }

  // Fetch S1 uses the held SRAM output during a stall and bypasses a refill on the advance cycle.
  val s1Fetch             = RegEnable(io.fetch.req.bits, io.fetch.req.fire)
  val s1FetchRefillWays   = fetchRefillWays(s1Fetch)
  val s1FetchRefillWindow = fetchRefillWindow(s1Fetch.halfwordOffset)
  array.io.refillDataWrite.bits.heldUpdate := s1FetchRefillWays
  val s1Windows = (0 until numWays).map { way =>
    Mux(s1FetchRefillWays(way), s1FetchRefillWindow, array.io.fetchDataRead.resp(way))
  }

  // Fetch S2 holds each way's window and applies matching refills before selecting the way.
  val s2Fetch             = RegEnable(s1Fetch, io.fetch.s1Fire)
  val s2FetchRefillWays   = fetchRefillWays(s2Fetch)
  val s2FetchRefillWindow = fetchRefillWindow(s2Fetch.halfwordOffset)
  val s2Windows           = (0 until numWays).map { way =>
    val s2HeldWindow = Reg(chiselTypeOf(io.fetch.s2Inst))
    when(io.fetch.s1Fire) {
      s2HeldWindow := s1Windows(way)
    }.elsewhen(s2FetchRefillWays(way)) {
      s2HeldWindow := s2FetchRefillWindow
    }
    Mux(s2FetchRefillWays(way), s2FetchRefillWindow, s2HeldWindow)
  }
  io.fetch.s2Inst := Mux1H(io.fetch.s2FetchWayOH, s2Windows)

  io.lookup.s2AllocWayOH := replaceWayOH(io.lookup.s2SetIdx)
  if (perSetReplacement) {
    replacers.zipWithIndex.foreach { case (repl, idx) =>
      val hit  = io.lookup.s2Hit.valid && io.lookup.s2SetIdx === idx.U
      val fill = s1RefillFire && s1RefillSet === idx.U
      when(hit && fill) {
        repl.updateMany(Seq(io.lookup.s2Hit.bits, refillWay))
      }.elsewhen(hit) {
        repl.update(io.lookup.s2Hit.bits)
      }.elsewhen(fill) {
        repl.update(refillWay)
      }
    }
  }

}
