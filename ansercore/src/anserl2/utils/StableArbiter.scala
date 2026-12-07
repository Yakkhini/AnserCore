/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.utils

import anserl2.Widths
import chisel3._
import chisel3.util._

/** Fixed priority on selection, locked until the selected producer fires. */
class StableArbiter[T <: Data](gen: T, inputs: Int) extends Module {
  require(inputs > 0)
  val io     = IO(new Bundle {
    val in     = Flipped(Vec(inputs, Decoupled(gen)))
    val out    = Decoupled(gen)
    val chosen = Output(UInt(Widths.index(inputs).W))
    val held   = Output(Bool())
  })
  val locked = RegInit(false.B)
  val held   = RegInit(0.U(Widths.index(inputs).W))
  io.held := locked
  val selected = Mux(locked, held, PriorityEncoder(VecInit(io.in.map(_.valid))))
  io.chosen                                := selected
  io.out.valid                             := io.in(selected).valid
  io.out.bits                              := io.in(selected).bits
  for (i <- 0 until inputs) io.in(i).ready := io.out.ready && io.out.valid && selected === i.U
  when(io.out.valid && !io.out.ready) {
    locked := true.B
    held   := selected
  }
  when(io.out.fire)(locked := false.B)
  assert(!locked || io.in(held).valid, "locked producer withdrew valid")
}
