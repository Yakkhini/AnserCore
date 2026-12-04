package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams

/** Combinational trap selection. The caller owns acceptance and registers the matching target. */
class AnsCsrTrap(val params: BundleParams) extends Module {
  val io    = IO(new Bundle {
    val request = Input(new AnsTrapRequest(params))
    val state   = Input(new AnsCsrState)
    val event   = Output(new AnsCsrTrapEvent)
    val target  = Output(UInt(params.pcWidth.W))
  })
  val trap  = io.request
  val s     = io.state
  val cause = trap.cause
  val toS   = Mux(trap.isInterrupt, trap.targetPrivilege === 1.U, s.privilege =/= 3.U && s.medeleg(cause))
  val tvec  = Mux(toS, s.stvec, s.mtvec)
  io.target          := (tvec & "hfffffffffffffffc".U) + Mux(trap.isInterrupt && tvec(1, 0) === 1.U, cause << 2, 0.U)
  io.event.privilege := Mux(toS, 1.U, 3.U)
  io.event.epc       := trap.pc
  io.event.cause     := (trap.isInterrupt.asUInt << 63) | cause
  // Cause/tval are normalized together by the exception producer/selector.
  io.event.tval      := Mux(trap.isInterrupt, 0.U, trap.trapValue)
}
