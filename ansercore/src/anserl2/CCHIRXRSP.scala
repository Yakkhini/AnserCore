/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._

import chisel3._
import chisel3.util._

class CCHIRXRSP(c: CompactCHIParams) extends Module {
  val io = IO(new Bundle {
    val rsp     = Flipped(Decoupled(new CompactCHIUpRspFlit(c)))
    val compAck = Decoupled(new CCHICompAck(c))
    val snpResp = Decoupled(new CCHISnoopResp(c))
  })

  val isCompAck = io.rsp.bits.opcode === CompactCHIOpcode.Rsp.CompAck
  val isSnpResp = io.rsp.bits.opcode === CompactCHIOpcode.Rsp.SnpResp
  io.rsp.ready := Mux(isCompAck, io.compAck.ready, Mux(isSnpResp, io.snpResp.ready, false.B))
  val fire = io.rsp.valid && io.rsp.ready
  assert(!io.rsp.valid || CompactCHIEdge.legalUpRsp(io.rsp.bits.opcode), "unsupported upstream RSP opcode")

  io.compAck.valid         := fire && isCompAck
  io.compAck.bits.traceTag := io.rsp.bits.traceTag
  io.compAck.bits.srcID    := io.rsp.bits.srcID
  io.compAck.bits.txnID    := io.rsp.bits.txnID
  io.snpResp.valid         := fire && isSnpResp
  io.snpResp.bits.traceTag := io.rsp.bits.traceTag
  io.snpResp.bits.srcID    := io.rsp.bits.srcID
  io.snpResp.bits.txnID    := io.rsp.bits.txnID
  io.snpResp.bits.respErr  := io.rsp.bits.respErr
  io.snpResp.bits.resp     := io.rsp.bits.resp
}
