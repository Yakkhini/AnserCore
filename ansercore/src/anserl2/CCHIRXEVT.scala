/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._

import chisel3._
import chisel3.util._

/** Converts Compact CHI RXEVT messages into internal event tasks. */
class CCHIRXEVT(c: CompactCHIParams, p: CacheParams) extends Module {
  require(c.addrBits == p.addrBits)
  require(
    c.upstreamNodeIdBits <= ProtocolWidths.nodeId,
    "L2 cache internal Client ID storage is narrower than Compact CHI UpstreamNodeID",
  )

  val io = IO(new Bundle {
    val evt  = Flipped(Decoupled(new CompactCHIEvtFlit(c, p.wayBits)))
    val task = Decoupled(new TaskBundle(p))
  })

  val task = Wire(new TaskBundle(p))
  task                  := 0.U.asTypeOf(new TaskBundle(p))
  task.tag              := CacheAddress.tag(io.evt.bits.addr, p)
  task.set              := CacheAddress.set(io.evt.bits.addr, p)
  task.off              := io.evt.bits.addr(5, 0)
  task.channel          := TaskChannel.Evt
  task.opcode           := Mux(
    io.evt.bits.opcode === CompactCHIOpcode.Evt.WriteBackFull,
    InternalOpcode.WriteBackFull,
    InternalOpcode.Evict,
  )
  task.srcID            := io.evt.bits.srcID
  task.tgtID            := io.evt.bits.tgtID
  task.txnID            := io.evt.bits.txnID
  task.upstreamTraceTag := io.evt.bits.traceTag
  task.traceTag         := io.evt.bits.traceTag
  // WayValid/Way are reserved for future Way persistence. Replacement is
  // currently owned entirely by the L2's DRRIP policy.
  task.wayMask          := Fill(p.ways, 1.U(1.W))
  task.txTarget         := (1 << TxTarget.CchiRsp).U(TxTarget.width.W)
  task.writeBackFull    := io.evt.bits.opcode === CompactCHIOpcode.Evt.WriteBackFull

  val supported = io.evt.bits.opcode === CompactCHIOpcode.Evt.Evict ||
    io.evt.bits.opcode === CompactCHIOpcode.Evt.WriteBackFull
  require(c.txnIdBits <= ProtocolWidths.txnId, "EVT TxnID exceeds the internal TaskBundle width")
  assert(!io.evt.valid || supported, "unsupported Compact CHI RXEVT opcode")
  assert(!io.evt.valid || !io.evt.bits.ns, "Compact CHI RXEVT requires NS=0")

  io.task.valid := io.evt.valid
  io.task.bits  := task
  io.evt.ready  := io.task.ready
}
