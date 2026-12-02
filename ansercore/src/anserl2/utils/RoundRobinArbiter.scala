/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.utils

import anserl2.Widths
import chisel3._
import chisel3.util._

/** Round-robin Decoupled arbiter with a stable selection under backpressure. */
class RoundRobinArbiter[T <: Data](gen: T, inputs: Int) extends Module {
  require(inputs > 0)
  val io             = IO(new Bundle {
    val in     = Flipped(Vec(inputs, Decoupled(gen)))
    val out    = Decoupled(gen)
    val chosen = Output(UInt(Widths.index(inputs).W))
    val held   = Output(Bool())
  })
  private val ptr    = RegInit(0.U(Widths.index(inputs).W))
  private val locked = RegInit(false.B)
  private val held   = RegInit(0.U(Widths.index(inputs).W))
  val choices        = (0 until inputs).map { start =>
    val valid  = VecInit((0 until inputs).map(offset => io.in((start + offset) % inputs).valid))
    val offset = PriorityEncoder(valid)
    val actual = VecInit((0 until inputs).map(offset => ((start + offset) % inputs).U(Widths.index(inputs).W)))(offset)
    (valid.asUInt.orR, actual)
  }
  val found          = choices.zipWithIndex
    .map { case ((valid, _), start) =>
      (ptr === start.U) && valid
    }
    .reduce(_ || _)
  val selection      = Mux1H(choices.zipWithIndex.map { case ((_, actual), start) =>
    (ptr === start.U) -> actual
  })
  val selected       = Mux(locked, held, selection)
  val selectedValid  = Mux(locked, io.in(held).valid, found)
  io.chosen                                := selected
  io.held                                  := locked
  io.out.valid                             := selectedValid
  io.out.bits                              := io.in(selected).bits
  for (i <- 0 until inputs) io.in(i).ready := io.out.ready && selectedValid && selected === i.U
  when(!locked && io.out.valid && !io.out.ready) {
    locked := true.B
    held   := selected
  }
  when(io.out.fire) {
    locked := false.B
    ptr    := Mux(selected === (inputs - 1).U, 0.U, selected + 1.U)
  }
  assert(!locked || io.in(held).valid, "locked producer withdrew valid")
}
