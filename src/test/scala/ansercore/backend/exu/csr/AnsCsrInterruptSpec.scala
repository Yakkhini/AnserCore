package ansercore.backend.exu.csr

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.issue.IssueTestUtils.zero

class AnsCsrInterruptSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "AnsCsrInterrupt"
  it should "prioritize target privilege and standard causes while waking WFI independently" in {
    test(new AnsCsrInterrupt) { d =>
      zero(d.io.state); zero(d.io.platform)
      d.io.state.privilege.poke(3.U); d.io.state.mstatus.poke(8.U); d.io.state.mie.poke(0xaaa.U)
      d.io.state.mip.poke(0x222.U)
      d.io.platform.meip.poke(true.B); d.io.platform.msip.poke(true.B); d.io.platform.mtip.poke(true.B)
      d.io.candidate.bits.cause.expect(11.U)
      d.io.platform.meip.poke(false.B); d.io.candidate.bits.cause.expect(3.U)
      d.io.platform.msip.poke(false.B); d.io.candidate.bits.cause.expect(7.U)
      d.io.platform.mtip.poke(false.B); d.io.candidate.bits.cause.expect(9.U)
      d.io.state.mideleg.poke(0x222.U)
      d.io.candidate.valid.expect(false.B); d.io.wake.expect(true.B)
      d.io.state.privilege.poke(1.U); d.io.state.mstatus.poke(0.U)
      d.io.candidate.valid.expect(false.B); d.io.wake.expect(true.B)
      d.io.state.privilege.poke(0.U)
      d.io.candidate.valid.expect(true.B); d.io.candidate.bits.targetPrivilege.expect(1.U)
      d.io.candidate.bits.cause.expect(9.U)
      d.io.platform.meip.poke(true.B)
      d.io.candidate.bits.targetPrivilege.expect(3.U); d.io.candidate.bits.cause.expect(11.U)
      d.io.platform.meip.poke(false.B); d.io.state.mip.poke(0x22.U)
      d.io.candidate.bits.cause.expect(1.U)
      d.io.state.mip.poke(0x20.U); d.io.candidate.bits.cause.expect(5.U)
      d.io.state.mie.poke(0.U); d.io.wake.expect(false.B); d.io.candidate.valid.expect(false.B)
    }
  }
}
