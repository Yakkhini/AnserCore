/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._

import chisel3._
import chisel3.util._

/** Serializes one no-data completion into a Compact CHI RSP flit. */
class CCHITXRSP(c: CompactCHIParams, p: CacheParams) extends Module {
  require(c.downRspOpcodeBits >= 3, "L2 CCHITXRSP requires 3 DnRSP Opcode bits for CompCMO")
  val io = IO(new Bundle {
    val task     = Flipped(Decoupled(new TaskBundle(p)))
    val rsp      = Decoupled(new CompactCHIDownRspFlit(c))
    val l2NodeId = Input(UInt(c.downstreamNodeIdBits.W))
  })

  val active  = RegInit(false.B)
  val taskReg = RegInit(0.U.asTypeOf(new TaskBundle(p)))
  io.task.ready := !active || io.rsp.ready
  when(io.task.fire) {
    active  := true.B
    taskReg := io.task.bits
  }.elsewhen(io.rsp.fire) {
    active := false.B
  }

  val isCompStash = InternalOpcode.isStash(taskReg.opcode) && taskReg.expCompStash
  val rspOpcode   = Mux(
    taskReg.opcode === InternalOpcode.WriteBackFull,
    CompactCHIOpcode.Rsp.CompDBIDResp,
    Mux(
      InternalOpcode.isCmo(taskReg.opcode),
      CompactCHIOpcode.Rsp.CompCMO,
      Mux(isCompStash, CompactCHIOpcode.Rsp.CompStash, CompactCHIOpcode.Rsp.Comp),
    ),
  )
  val rspErr      = Mux(
    taskReg.denied,
    CompactCHIRespErr.NDERR,
    Mux(taskReg.corrupt, CompactCHIRespErr.DERR, CompactCHIRespErr.NoError),
  )

  if (ProtocolWidths.txnId > c.txnIdBits) {
    assert(
      !active || taskReg.txnID < (BigInt(1) << c.txnIdBits).U,
      "response TxnID does not fit Compact CHI TxnID width",
    )
  }
  io.rsp.valid         := active
  io.rsp.bits.txnID    := taskReg.txnID
  io.rsp.bits.srcID    := io.l2NodeId
  io.rsp.bits.tgtID    := taskReg.srcID
  io.rsp.bits.opcode   := rspOpcode
  io.rsp.bits.dbID     := Mux(isCompStash, 0.U, taskReg.dbID)
  io.rsp.bits.respErr  := rspErr
  io.rsp.bits.resp     := Mux(isCompStash, 0.U, taskReg.resp)
  io.rsp.bits.cBusy    := 0.U
  io.rsp.bits.traceTag := taskReg.upstreamTraceTag
}
