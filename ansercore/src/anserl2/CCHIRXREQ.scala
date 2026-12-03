/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._

import anserl2.utils.StableArbiter
import chisel3._
import chisel3.util._

/** Converts Compact CHI RXREQ and local prefetch requests into TaskBundle. */
class CCHIRXREQ(c: CompactCHIParams, p: CacheParams, trackVirtualAddress: Boolean = false) extends Module {
  require(c.addrBits == p.addrBits, "Compact CHI and cache address widths must match")
  require(
    c.upstreamNodeIdBits <= ProtocolWidths.nodeId,
    "L2 cache internal Client ID storage is narrower than Compact CHI UpstreamNodeID",
  )
  require(c.tagAliasBits == p.aliasBits, "Compact CHI TagAlias_Width must match the cache alias width")

  val io = IO(new Bundle {
    val req          = Flipped(Decoupled(new CompactCHIReqFlit(c, p.wayBits)))
    val vaddr        = Input(UInt(ProtocolWidths.vaddr.W))
    val vaddrValid   = Option.when(trackVirtualAddress)(Input(Bool()))
    val prefetchTask = Flipped(Decoupled(new PrefetchReq(p)))
    val task         = Decoupled(new TaskBundle(p))
    val held         = Output(Bool())
  })

  val reqTask = Wire(new TaskBundle(p))
  reqTask                             := 0.U.asTypeOf(new TaskBundle(p))
  reqTask.tag                         := CacheAddress.tag(io.req.bits.addr, p)
  reqTask.set                         := CacheAddress.set(io.req.bits.addr, p)
  reqTask.off                         := io.req.bits.addr(5, 0)
  reqTask.channel                     := TaskChannel.Req
  reqTask.opcode                      := CompactChiRequest.internalOpcode(io.req.bits.opcode)
  reqTask.size                        := io.req.bits.size
  reqTask.srcID                       := io.req.bits.srcID
  reqTask.tgtID                       := io.req.bits.tgtID
  reqTask.txnID                       := io.req.bits.txnID
  reqTask.upstreamTraceTag            := io.req.bits.traceTag
  reqTask.traceTag                    := io.req.bits.traceTag
  reqTask.expCompData                 := io.req.bits.expCompData
  reqTask.expCompStash                := io.req.bits.expCompStash
  // TagAlias_Width may be zero; the internal field then reserves one zero bit.
  if (p.aliasBits == 0) reqTask.alias := 0.U else reqTask.alias := io.req.bits.tagAlias
  reqTask.vaddr                       := io.vaddr
  reqTask.vaddrValid                  := io.vaddrValid.getOrElse(false.B)
  // WayValid/Way are reserved for future Way persistence. Replacement is
  // currently owned entirely by the L2's DRRIP policy.
  reqTask.wayMask                     := Fill(p.ways, 1.U(1.W))
  reqTask.txTarget                    := CompactChiRequest.initialTxTarget(io.req.bits.opcode, io.req.bits.expCompStash)

  val pftTask = Wire(new TaskBundle(p))
  pftTask                  := 0.U.asTypeOf(new TaskBundle(p))
  pftTask.tag              := CacheAddress.tag(io.prefetchTask.bits.address, p)
  pftTask.set              := CacheAddress.set(io.prefetchTask.bits.address, p)
  pftTask.off              := io.prefetchTask.bits.address(5, 0)
  pftTask.channel          := TaskChannel.Req
  pftTask.opcode           := Mux(io.prefetchTask.bits.unique, InternalOpcode.StashUnique, InternalOpcode.StashShared)
  pftTask.size             := 6.U
  pftTask.fromL2pft        := true.B
  pftTask.prefetchSource   := io.prefetchTask.bits.source
  pftTask.prefetchAddress  := io.prefetchTask.bits.address
  pftTask.traceTag         := io.prefetchTask.bits.traceTag
  pftTask.upstreamTraceTag := io.prefetchTask.bits.traceTag
  pftTask.prefetchTraceTag := io.prefetchTask.bits.traceTag
  pftTask.pftResp          := true.B
  pftTask.wayMask          := Fill(p.ways, 1.U(1.W))

  val reqSupported = CompactChiRequest.isSupported(io.req.bits.opcode)
  require(c.txnIdBits <= ProtocolWidths.txnId, "REQ TxnID exceeds the internal TaskBundle width")
  val isMmio       = io.req.bits.opcode === CompactCHIOpcode.Req.ReadNoSnp ||
    io.req.bits.opcode === CompactCHIOpcode.Req.WriteNoSnpPtl ||
    io.req.bits.opcode === CompactCHIOpcode.Req.WriteNoSnpFull
  assert(!io.req.valid || reqSupported, "unsupported Compact CHI RXREQ opcode")
  assert(!io.req.valid || isMmio || !io.req.bits.ns, "cacheable Compact CHI RXREQ requires NS=0")
  // MMIO requests are routed away from the slice, so every request seen here
  // is cacheable; the TaskBundle does not carry an ordering contract.
  assert(!io.req.valid || io.req.bits.order === 0.U, "cacheable Compact CHI RXREQ requires Order=0")
  assert(!io.req.valid || !io.req.bits.excl, "exclusive Compact CHI RXREQ is unsupported")

  val ingress = Module(new StableArbiter(new TaskBundle(p), 2))
  ingress.io.in(0).valid := io.req.valid && reqSupported
  ingress.io.in(0).bits  := reqTask
  ingress.io.in(1).valid := io.prefetchTask.valid
  ingress.io.in(1).bits  := pftTask
  io.task                <> ingress.io.out
  io.held                := ingress.io.held
  io.req.ready           := reqSupported && ingress.io.in(0).ready
  io.prefetchTask.ready  := ingress.io.in(1).ready
}
