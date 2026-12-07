/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import chisel3._
import chisel3.util._

/** Internal clean-and-invalidate scan. A promised/accepted line drains even if flush deasserts; a subsequent assertion
  * starts a fresh scan.
  */
class FlushCtl(p: CacheParams) extends Module {
  val io      = IO(new Bundle {
    val flush    = Input(Bool())
    val task     = Decoupled(new TaskBundle(p))
    val lineDone = Input(Bool())
    val snpBlock = Input(Bool())
    val done     = Output(Bool())
    val busy     = Output(Bool())
  })
  val active  = RegInit(false.B)
  val waiting = RegInit(false.B)
  val offered = RegInit(false.B)
  val cancel  = RegInit(false.B)
  val doneReg = RegInit(false.B)
  io.busy := active || waiting || offered
  val set = RegInit(0.U(p.setBits.W))
  val way = RegInit(0.U(p.wayBits.W))

  when(!io.flush) {
    doneReg := false.B
    when(active && (waiting || offered)) {
      cancel := true.B
    }.otherwise {
      active := false.B
      set    := 0.U
      way    := 0.U
      cancel := false.B
    }
  }.elsewhen(!active && !doneReg) {
    active := true.B
    cancel := false.B
  }

  io.task.valid        := offered || active && !waiting && !cancel && io.flush && !io.snpBlock
  io.task.bits         := 0.U.asTypeOf(new TaskBundle(p))
  io.task.bits.channel := TaskChannel.Req
  io.task.bits.opcode  := InternalOpcode.CleanInvalid
  io.task.bits.set     := set
  io.task.bits.cmoAll  := true.B
  io.task.bits.cmoWay  := way
  io.task.bits.wayMask := Fill(p.ways, 1.U(1.W))
  when(io.task.valid && !io.task.ready)(offered := true.B)
  when(io.task.fire) {
    offered := false.B
    waiting := true.B
  }
  when(active && waiting && io.lineDone) {
    waiting := false.B
    when(cancel || !io.flush) {
      active := false.B
      cancel := false.B
      set    := 0.U
      way    := 0.U
    }.elsewhen(way === (p.ways - 1).U) {
      way := 0.U
      when(set === (p.sets - 1).U) {
        active  := false.B
        doneReg := true.B
      }.otherwise(set := set + 1.U)
    }.otherwise(way := way + 1.U)
  }
  io.done              := doneReg
}
