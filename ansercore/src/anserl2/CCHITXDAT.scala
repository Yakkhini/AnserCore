/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._

import chisel3._
import chisel3.util._

/** Serializes one internal cache-line response into two Compact CHI DAT flits. */
class CCHITXDAT(c: CompactCHIParams, p: CacheParams) extends Module {
  require(c.dataBits == p.dataBits)
  require(p.beatCount == 2, "CCHITXDAT currently supports the documented two-beat line")

  val io = IO(new Bundle {
    val task     = Flipped(Decoupled(new TaskWithData(p)))
    val dat      = Decoupled(new CompactCHIDownDatFlit(c))
    val l2NodeId = Input(UInt(c.downstreamNodeIdBits.W))
  })

  val active      = RegInit(false.B)
  val taskReg     = RegInit(0.U.asTypeOf(new TaskWithData(p)))
  val pendingMask = RegInit(0.U(p.beatCount.W))
  val fullMask    = Fill(p.beatCount, 1.U(1.W))

  def beatMaskOf(task: TaskWithData): UInt =
    Mux(task.task.beatMask.orR, task.task.beatMask, fullMask)

  // The critical beat is offered in the cycle the task is accepted. Gating
  // valid on dat.ready would loop through the slice arbiter, whose ready
  // depends on valid. Backpressure still latches the task; the same beat
  // stays valid after the clock until it is taken.
  val offerNow   = !active && io.task.valid
  val source     = Mux(offerNow, io.task.bits, taskReg)
  val sourceMask = Mux(offerNow, beatMaskOf(io.task.bits), pendingMask)

  io.task.ready := !active

  val firstDataId   = Mux(source.task.off(5), 1.U, 0.U)
  val secondDataId  = Mux(source.task.off(5), 0.U, 1.U)
  val firstLane     = Mux(source.task.off(5), 1.U, 0.U)
  val secondLane    = Mux(source.task.off(5), 0.U, 1.U)
  val currentDataId = Mux(sourceMask(firstDataId), firstDataId, secondDataId)
  val currentLane   = Mux(currentDataId === firstDataId, firstLane, secondLane)

  when(io.dat.fire) {
    val nextMask = sourceMask & ~UIntToOH(currentDataId, p.beatCount)
    pendingMask := nextMask
    active      := nextMask.orR
    when(offerNow)(taskReg := io.task.bits)
  }.elsewhen(io.task.fire) {
    active      := true.B
    taskReg     := io.task.bits
    pendingMask := beatMaskOf(io.task.bits)
  }

  if (ProtocolWidths.txnId > c.txnIdBits) {
    assert(
      !io.dat.valid || source.task.txnID < (BigInt(1) << c.txnIdBits).U,
      "data response TxnID does not fit Compact CHI TxnID width",
    )
  }
  io.dat.valid       := active || offerNow
  io.dat.bits.txnID  := source.task.txnID
  io.dat.bits.srcID  := io.l2NodeId
  io.dat.bits.tgtID  := source.task.srcID
  io.dat.bits.opcode := CompactCHIOpcode.Dat.CompData
  val needsCompAck = source.task.opcode === InternalOpcode.ReadShared ||
    source.task.opcode === InternalOpcode.ReadUnique
  io.dat.bits.dbID       := Mux(needsCompAck, source.task.dbID, 0.U)
  io.dat.bits.respErr    := Mux(
    source.task.denied,
    CompactCHIRespErr.NDERR,
    Mux(source.task.corrupt, CompactCHIRespErr.DERR, CompactCHIRespErr.NoError),
  )
  io.dat.bits.resp       := source.task.resp
  io.dat.bits.dataSource := 0.U
  io.dat.bits.cBusy      := 0.U
  io.dat.bits.dataID     := currentDataId
  io.dat.bits.data       := source.data.data(currentLane)
  io.dat.bits.traceTag   := source.task.upstreamTraceTag
}
