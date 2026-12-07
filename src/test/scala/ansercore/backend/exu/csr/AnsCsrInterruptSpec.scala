package ansercore.backend.exu.csr

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.issue.IssueTestUtils.zero

// Integration harness keeps pending-source tests distinct from qualification logic.
class AnsCsrInterruptHarness extends Module {
  val io      = IO(new Bundle {
    val state     = Input(new AnsCsrState)
    val platform  = Input(new AnsCsrPlatformIO)
    val candidate = Output(chisel3.util.Valid(new AnsInterruptInfo))
    val wake      = Output(Bool())
  })
  val pending = Module(new AnsCsrInterruptPending)
  val filter  = Module(new AnsCsrInterrupt)
  pending.io.state.software         := io.state.machine.mip
  pending.io.state.stimecmp         := io.state.supervisor.stimecmp
  pending.io.state.stce             := io.state.machine.menvcfg(63)
  pending.io.platform               := io.platform
  filter.io.pending                 := pending.io.pending
  filter.io.state.privilege         := io.state.privilege
  filter.io.state.mie               := io.state.machine.mie
  filter.io.state.mideleg           := io.state.machine.mideleg
  filter.io.state.machineEnabled    := io.state.machine.mstatus(3)
  filter.io.state.supervisorEnabled := io.state.machine.mstatus(1)
  io.candidate                      := filter.io.candidate
  io.wake                           := filter.io.wake
}

class AnsCsrInterruptSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "AnsCsrInterrupt"
  it should "prioritize target privilege and standard causes while waking WFI independently" in {
    test(new AnsCsrInterruptHarness) { d =>
      zero(d.io.state)
      zero(d.io.platform)
      d.io.state.privilege.poke(AnsPrivilege.MValue)
      d.io.state.machine.mstatus.poke(8.U)
      d.io.state.machine.mie.poke(AnsCsrField.Interrupt.EnableMask.U)
      d.io.state.machine.mip.poke(AnsCsrField.Interrupt.MachineDelegationMask.U)
      d.io.platform.meip.poke(true.B)
      d.io.platform.msip.poke(true.B)
      d.io.platform.mtip.poke(true.B)
      d.io.candidate.bits.cause.expect(AnsTrapCause.MachineExternalInterrupt.U)
      d.io.platform.meip.poke(false.B)
      d.io.candidate.bits.cause.expect(AnsTrapCause.MachineSoftwareInterrupt.U)
      d.io.platform.msip.poke(false.B)
      d.io.candidate.bits.cause.expect(AnsTrapCause.MachineTimerInterrupt.U)
      d.io.platform.mtip.poke(false.B)
      d.io.candidate.bits.cause.expect(AnsTrapCause.SupervisorExternalInterrupt.U)
      d.io.state.machine.mideleg.poke(AnsCsrField.Interrupt.MachineDelegationMask.U)
      d.io.candidate.valid.expect(false.B)
      d.io.wake.expect(true.B)
      d.io.state.privilege.poke(AnsPrivilege.SValue)
      d.io.state.machine.mstatus.poke(0.U)
      d.io.candidate.valid.expect(false.B)
      d.io.wake.expect(true.B)
      d.io.state.privilege.poke(AnsPrivilege.UValue)
      d.io.candidate.valid.expect(true.B)
      d.io.candidate.bits.targetPrivilege.expect(1.U)
      d.io.candidate.bits.cause.expect(AnsTrapCause.SupervisorExternalInterrupt.U)
      d.io.platform.meip.poke(true.B)
      d.io.candidate.bits.targetPrivilege.expect(AnsPrivilege.MValue)

      d.io.candidate.bits.cause.expect(AnsTrapCause.MachineExternalInterrupt.U)
      d.io.platform.meip.poke(false.B)
      d.io.state.machine.mip
        .poke(((BigInt(1) << AnsCsrField.Interrupt.SSIP) | (BigInt(1) << AnsCsrField.Interrupt.STIP)).U)
      d.io.candidate.bits.cause.expect(AnsTrapCause.SupervisorSoftwareInterrupt.U)
      d.io.state.machine.mip.poke((BigInt(1) << AnsCsrField.Interrupt.STIP).U)
      d.io.candidate.bits.cause.expect(AnsTrapCause.SupervisorTimerInterrupt.U)
      d.io.state.machine.mie.poke(0.U)
      d.io.wake.expect(false.B)
      d.io.candidate.valid.expect(false.B)
    }
  }
}
