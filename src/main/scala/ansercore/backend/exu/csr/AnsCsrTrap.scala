package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams

class AnsCsrTrapState extends Bundle {
  val privilege = UInt(2.W)
  val medeleg   = UInt(64.W)
  val mtvec     = UInt(64.W)
  val stvec     = UInt(64.W)
}

/** Select destination and vector; ROB already selected the synchronous cause and tval. */
class AnsCsrTrapHandle(params: BundleParams) extends Module {
  val io     = IO(new Bundle {
    val request   = Input(new AnsTrapRequest(params))
    val state     = Input(new AnsCsrTrapState)
    val toS       = Output(Bool())
    val registers = Output(new AnsCsrTrapRegisters)
    val target    = Output(UInt(params.pcWidth.W))
  })
  import AnsCsrField.TrapVector
  val t      = io.request
  val toS    = Mux(
    t.isInterrupt,
    t.targetPrivilege === AnsPrivilege.SValue,
    io.state.privilege =/= AnsPrivilege.MValue && io.state.medeleg(t.cause),
  )
  val tvec   = Mux(toS, io.state.stvec, io.state.mtvec)
  val offset = Mux(
    t.isInterrupt && tvec(TrapVector.ModeHi, TrapVector.ModeLo) === TrapVector.Vectored.U,
    t.cause << TrapVector.BaseLo,
    0.U,
  )
  io.toS             := toS
  io.target          := (tvec & TrapVector.BaseMask.U(64.W)) + offset
  io.registers.epc   := t.pc
  io.registers.cause := (t.isInterrupt.asUInt << 63) | t.cause
  io.registers.tval  := Mux(t.isInterrupt, 0.U, t.trapValue)
}
