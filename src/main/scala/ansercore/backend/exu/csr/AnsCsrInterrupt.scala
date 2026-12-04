package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._

/** Writes and xRET are visible in the first cycle of their new state. */
class AnsCsrInterrupt extends Module {
  val io        = IO(new Bundle {
    val state     = Input(new AnsCsrState)
    val platform  = Input(new AnsCsrPlatformIO)
    val pending   = Output(UInt(64.W))
    val time      = Output(UInt(64.W))
    val candidate = Output(Valid(new AnsInterruptInfo))
    val wake      = Output(Bool())
  })
  val time      = RegInit(0.U(64.W))
  val timeValid = RegInit(false.B)
  when(io.platform.time.valid) { time := io.platform.time.bits; timeValid := true.B }
  val now       = Mux(io.platform.time.valid, io.platform.time.bits, time)
  val timer     = (timeValid || io.platform.time.valid) && now >= io.state.stimecmp
  val software  = io.state.mip
  val pending   = (software & 0x202.U) | (io.platform.meip.asUInt << 11) |
    (io.platform.msip.asUInt << 3) | (io.platform.mtip.asUInt << 7) |
    (io.platform.seip.asUInt << 9) | (Mux(io.state.menvcfg(63), timer, software(5)).asUInt << 5)
  io.pending := pending
  io.time    := now
  io.wake    := (pending & io.state.mie & AnsCsrField.interruptMask.U).orR
  val causes     = Seq(11, 3, 7, 9, 1, 5)
  val enabled    = pending & io.state.mie
  val machine    = causes.map(i =>
    enabled(i) && !io.state.mideleg(i) &&
      (io.state.privilege < 3.U || io.state.mstatus(3))
  )
  val supervisor = causes.map(i =>
    enabled(i) && io.state.mideleg(i) &&
      (io.state.privilege === 0.U || (io.state.privilege === 1.U && io.state.mstatus(1)))
  )
  val m          = machine.reduce(_ || _)
  io.candidate.valid                := m || supervisor.reduce(_ || _)
  io.candidate.bits.targetPrivilege := Mux(m, 3.U, 1.U)
  io.candidate.bits.cause           := PriorityMux(
    (machine ++ supervisor).zip((causes ++ causes).map(_.U(6.W))) :+ (true.B -> 0.U(6.W))
  )
}
