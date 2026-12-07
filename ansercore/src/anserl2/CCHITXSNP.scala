/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._

import chisel3._
import chisel3.util._

/** Sends an MSHR-generated snoop to the upstream L1D. */
class CCHITXSNP(c: CompactCHIParams) extends Module {
  val io = IO(new Bundle {
    val task     = Flipped(Decoupled(new CCHISnoopTask(c)))
    val snp      = Decoupled(new CompactCHISnpFlit(c))
    val l2NodeId = Input(UInt(c.downstreamNodeIdBits.W))
  })

  io.snp.valid         := io.task.valid
  io.task.ready        := io.snp.ready
  io.snp.bits          := 0.U.asTypeOf(new CompactCHISnpFlit(c))
  io.snp.bits.txnID    := io.task.bits.snoopTxnID
  io.snp.bits.srcID    := io.l2NodeId
  io.snp.bits.tgtID    := io.task.bits.targetID
  io.snp.bits.opcode   := io.task.bits.chiOpcode
  io.snp.bits.addr     := io.task.bits.address(c.addrBits - 1, 3)
  io.snp.bits.tagAlias := io.task.bits.tagAlias
  // SNP has no TagAlias field and no data payload: the snoop address is the
  // physical line address shifted by 3, with no alias bits overlaid.
  assert(
    !io.task.valid || Cat(io.snp.bits.addr, 0.U(3.W)) === io.task.bits.address,
    "Compact CHI Snoop address must be the physical line address shifted by 3",
  )
  io.snp.bits.ns       := false.B
  io.snp.bits.traceTag := io.task.bits.traceTag
}
