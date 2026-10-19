// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._

class CsrPendingState   extends Bundle {
  val software = UInt(64.W)
  val stimecmp = UInt(64.W)
  val stce     = Bool()
}
class CsrInterruptState extends Bundle {
  val privilege         = UInt(2.W)
  val mie               = UInt(64.W)
  val mideleg           = UInt(64.W)
  val machineEnabled    = Bool()
  val supervisorEnabled = Bool()
}

/** One visible pending value shared by CSR reads and interrupt qualification. */
class CsrInterruptPending extends Module {
  val io    = IO(new Bundle {
    val state    = Input(new CsrPendingState)
    val platform = Input(new CsrPlatformIO)
    val pending  = Output(UInt(64.W))
    val time     = Output(UInt(64.W))
  })
  import CsrField.Interrupt
  val timer = Module(new CsrSstcTimer)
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
class CsrInterrupt extends Module {
  val io      = IO(new Bundle {
    val state     = Input(new CsrInterruptState)
    val pending   = Input(UInt(64.W))
    val candidate = Output(Valid(new InterruptInfo))
    val wake      = Output(Bool())
  })
  val enabled = io.pending & io.state.mie
  io.wake := (enabled & CsrField.Interrupt.EnableMask.U(64.W)).orR
  val causes         = Seq(
    TrapCause.MachineExternalInterrupt,
    TrapCause.MachineSoftwareInterrupt,
    TrapCause.MachineTimerInterrupt,
    TrapCause.SupervisorExternalInterrupt,
    TrapCause.SupervisorSoftwareInterrupt,
    TrapCause.SupervisorTimerInterrupt,
  )
  val machine        = causes.map(c =>
    enabled(c) && !io.state.mideleg(c) &&
      (io.state.privilege < Privilege.MValue || io.state.machineEnabled)
  )
  val supervisor     = causes.map(c =>
    enabled(c) && io.state.mideleg(c) &&
      (io.state.privilege === Privilege.UValue || (io.state.privilege === Privilege.SValue && io.state.supervisorEnabled))
  )
  val machinePending = machine.reduce(_ || _)
  io.candidate.valid                := machinePending || supervisor.reduce(_ || _)
  io.candidate.bits.targetPrivilege := Mux(machinePending, Privilege.MValue, Privilege.SValue)
  io.candidate.bits.cause           := PriorityMux(
    (machine ++ supervisor).zip((causes ++ causes).map(_.U(6.W))) :+ (true.B -> 0.U(6.W))
  )
}
