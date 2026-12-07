package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._

class AnsCsrPendingState   extends Bundle {
  val software = UInt(64.W)
  val stimecmp = UInt(64.W)
  val stce     = Bool()
}
class AnsCsrInterruptState extends Bundle {
  val privilege         = UInt(2.W)
  val mie               = UInt(64.W)
  val mideleg           = UInt(64.W)
  val machineEnabled    = Bool()
  val supervisorEnabled = Bool()
}

/** One visible pending value shared by CSR reads and interrupt qualification. */
class AnsCsrInterruptPending extends Module {
  val io    = IO(new Bundle {
    val state    = Input(new AnsCsrPendingState)
    val platform = Input(new AnsCsrPlatformIO)
    val pending  = Output(UInt(64.W))
    val time     = Output(UInt(64.W))
  })
  import AnsCsrField.Interrupt
  val timer = Module(new AnsCsrSstcTimer)
  timer.io.enabled      := io.state.stce
  timer.io.compare      := io.state.stimecmp
  timer.io.softwareStip := io.state.software(Interrupt.STIP)
  timer.io.time         := io.platform.time
  io.time               := timer.io.timeValue
  io.pending            := (io.state.software & Interrupt.SoftwareWritableMipMask.U(64.W)) |
    (io.platform.meip.asUInt << Interrupt.MEIP) |
    (io.platform.msip.asUInt << Interrupt.MSIP) |
    (io.platform.mtip.asUInt << Interrupt.MTIP) |
    (io.platform.seip.asUInt << Interrupt.SEIP) |
    (timer.io.stip.asUInt << Interrupt.STIP)
}

/** Combinational qualification; acceptance and the precise PC belong to ROB, never a delay chain. */
class AnsCsrInterrupt extends Module {
  val io      = IO(new Bundle {
    val state     = Input(new AnsCsrInterruptState)
    val pending   = Input(UInt(64.W))
    val candidate = Output(Valid(new AnsInterruptInfo))
    val wake      = Output(Bool())
  })
  val enabled = io.pending & io.state.mie
  io.wake := (enabled & AnsCsrField.Interrupt.EnableMask.U(64.W)).orR
  val causes         = Seq(
    AnsTrapCause.MachineExternalInterrupt,
    AnsTrapCause.MachineSoftwareInterrupt,
    AnsTrapCause.MachineTimerInterrupt,
    AnsTrapCause.SupervisorExternalInterrupt,
    AnsTrapCause.SupervisorSoftwareInterrupt,
    AnsTrapCause.SupervisorTimerInterrupt,
  )
  val machine        = causes.map(c =>
    enabled(c) && !io.state.mideleg(c) &&
      (io.state.privilege < AnsPrivilege.MValue || io.state.machineEnabled)
  )
  val supervisor     = causes.map(c =>
    enabled(c) && io.state.mideleg(c) &&
      (io.state.privilege === AnsPrivilege.UValue || (io.state.privilege === AnsPrivilege.SValue && io.state.supervisorEnabled))
  )
  val machinePending = machine.reduce(_ || _)
  io.candidate.valid                := machinePending || supervisor.reduce(_ || _)
  io.candidate.bits.targetPrivilege := Mux(machinePending, AnsPrivilege.MValue, AnsPrivilege.SValue)
  io.candidate.bits.cause           := PriorityMux(
    (machine ++ supervisor).zip((causes ++ causes).map(_.U(6.W))) :+ (true.B -> 0.U(6.W))
  )
}
