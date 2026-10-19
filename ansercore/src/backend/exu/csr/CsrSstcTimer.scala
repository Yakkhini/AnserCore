// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._

/** Sstc timer compare logic; STIP falls back to the software-owned pending bit when STCE is clear. */
class CsrSstcTimer extends Module {
  val io = IO(new Bundle {
    val enabled      = Input(Bool())
    val compare      = Input(UInt(64.W))
    val softwareStip = Input(Bool())
    val time         = Input(Valid(UInt(64.W)))
    val timeValue    = Output(UInt(64.W))
    val stip         = Output(Bool())
  })

  val lastTime = RegInit(0.U(64.W))
  val hasTime  = RegInit(false.B)
  when(io.time.valid) {
    lastTime := io.time.bits
    hasTime  := true.B
  }

  val now          = Mux(io.time.valid, io.time.bits, lastTime)
  val timerPending = (hasTime || io.time.valid) && now >= io.compare
  io.timeValue := now
  io.stip      := Mux(io.enabled, timerPending, io.softwareStip)
}
