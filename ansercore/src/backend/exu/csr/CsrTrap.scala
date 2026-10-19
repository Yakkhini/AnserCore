// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams

class CsrTrapState extends Bundle {
  val privilege = UInt(2.W)
  val medeleg   = UInt(64.W)
  val mtvec     = UInt(64.W)
  val stvec     = UInt(64.W)
}

/** Select destination and vector; ROB already selected the synchronous cause and tval. */
class CsrTrapHandle(params: BundleParams) extends Module {
  val io     = IO(new Bundle {
    val request = Input(new TrapRequest(params))
    val state   = Input(new CsrTrapState)
    val toS     = Output(Bool())
    val payload = Output(new CsrTrapPayload)
    val target  = Output(UInt(params.pcWidth.W))
  })
  import CsrField.TrapVector
  val t      = io.request
  val toS    = Mux(
    t.isInterrupt,
    t.targetPrivilege === Privilege.SValue,
    io.state.privilege =/= Privilege.MValue && io.state.medeleg(t.cause),
  )
  val tvec   = Mux(toS, io.state.stvec, io.state.mtvec)
  val offset = Mux(
    t.isInterrupt && tvec(TrapVector.ModeHi, TrapVector.ModeLo) === TrapVector.Vectored.U,
    t.cause << TrapVector.BaseLo,
    0.U,
  )
  io.toS           := toS
  io.target        := (tvec & TrapVector.BaseMask.U(64.W)) + offset
  io.payload.epc   := t.pc
  io.payload.cause := (t.isInterrupt.asUInt << 63) | t.cause
  io.payload.tval  := Mux(t.isInterrupt, 0.U, t.trapValue)
}
