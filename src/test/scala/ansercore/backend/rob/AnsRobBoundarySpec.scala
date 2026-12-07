package ansercore.backend.rob

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero

class AnsRobBoundarySpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "AnsRobBoundary"
  it should "hold the cut across trap backpressure and match the single target response" in {
    test(new AnsRobBoundary(BundleParams())) { d =>
      zero(d.io.capture)
      zero(d.io.interrupt)
      zero(d.io.target.bits)
      d.io.target.valid.poke(false.B)
      d.io.trap.ready.poke(false.B)
      d.io.flushAccepted.poke(false.B)
      d.io.capture.valid.poke(true.B)
      d.io.capture.bits.cut.poke(128.U)
      d.io.capture.bits.pc.poke(0x6002.U)
      d.io.capture.bits.cut.poke(128.U)
      d.io.capture.bits.pc.poke(0x6002.U)
      d.io.hold.expect(true.B)
      d.io.busy.expect(false.B)
      d.clock.step()
      d.io.capture.valid.poke(false.B)
      d.io.interrupt.valid.poke(true.B)
      d.io.interrupt.bits.cause.poke(7.U)
      d.io.interrupt.bits.targetPrivilege.poke(3.U)
      d.io.trap.valid.expect(true.B)
      d.io.flush.valid.expect(false.B)
      d.clock.step(3)
      d.io.trap.bits.pc.expect(0x6002.U)
      d.io.trap.bits.cut.expect(128.U)
      d.io.trap.ready.poke(true.B)
      d.io.trap.valid.expect(true.B)
      d.clock.step()
      d.io.trap.valid.expect(false.B)
      d.io.interrupt.valid.poke(false.B)
      d.io.target.valid.poke(true.B)
      d.io.target.bits.cut.poke(128.U)
      d.io.target.bits.target.poke(0x8000.U)
      d.io.flush.bits.robIdx.expect(128.U)
      d.io.flush.bits.target.expect(0x8000.U)
      d.clock.step(3)
      d.io.busy.expect(true.B)
      d.io.flushAccepted.poke(true.B)
      d.io.target.ready.expect(true.B)
      d.clock.step()
      d.io.busy.expect(false.B)
    }
  }
  it should "restart at the saved successor without trapping when a pending interrupt is withdrawn" in {
    test(new AnsRobBoundary(BundleParams())) { d =>
      zero(d.io.capture)
      zero(d.io.interrupt)
      zero(d.io.target.bits)
      d.io.target.valid.poke(false.B)
      d.io.trap.ready.poke(true.B)
      d.io.flushAccepted.poke(false.B)
      d.io.capture.valid.poke(true.B)
      d.io.capture.bits.pc.poke(0x1008.U)
      d.io.capture.bits.cut.poke(255.U)

      d.clock.step()
      d.io.capture.valid.poke(false.B)
      d.io.trap.valid.expect(false.B)
      d.io.trap.valid.expect(false.B)
      d.io.flush.valid.expect(true.B)
      d.io.flush.bits.target.expect(0x1008.U)
    }
  }
  it should "reselect live candidates before acceptance and keep the accepted cut through long stalls" in {
    test(new AnsRobBoundary(BundleParams())) { d =>
      zero(d.io.capture)
      zero(d.io.interrupt)
      zero(d.io.target.bits)
      d.io.trap.ready.poke(false.B)
      d.io.target.valid.poke(false.B)
      d.io.flushAccepted.poke(false.B)
      for (stall <- Seq(0, 1, 6, 16)) {
        d.io.capture.valid.poke(true.B)
        d.io.capture.bits.cut.poke(9.U)
        d.io.capture.bits.pc.poke(0x8020.U)
        d.io.interrupt.valid.poke(true.B)
        d.io.interrupt.bits.cause.poke(7.U)

        d.io.interrupt.bits.targetPrivilege.poke(3.U)
        d.io.hold.expect(true.B)
        d.clock.step()
        d.io.capture.valid.poke(false.B)
        if (stall > 0) d.clock.step(stall)
        d.io.interrupt.bits.cause.poke(1.U)
        d.io.interrupt.bits.targetPrivilege.poke(1.U)
        d.io.trap.bits.cause.expect(1.U)
        d.io.trap.bits.targetPrivilege.expect(1.U)
        d.io.trap.bits.cut.expect(9.U)
        d.io.trap.bits.pc.expect(0x8020.U)
        d.io.trap.ready.poke(true.B)
        d.clock.step()
        d.io.trap.ready.poke(false.B)
        d.io.interrupt.valid.poke(false.B)
        d.io.trap.valid.expect(false.B)
        d.io.flush.valid.expect(false.B)
        if (stall > 0) d.clock.step(stall)
        d.io.target.valid.poke(true.B)
        d.io.target.bits.cut.poke(9.U)
        d.io.target.bits.target.poke(0x9000.U)
        d.io.flush.valid.expect(true.B)
        d.io.flush.bits.target.expect(0x9000.U)

        d.io.flush.bits.isInterrupt.expect(true.B)
        if (stall > 0) d.clock.step(stall)
        d.io.hold.expect(true.B)
        d.io.target.ready.expect(false.B)
        d.io.flushAccepted.poke(true.B)
        d.io.target.ready.expect(true.B)
        d.clock.step()
        d.io.flushAccepted.poke(false.B)
        d.io.target.valid.poke(false.B)
        d.io.hold.expect(false.B)
      }
    }
  }
  it should "withdraw an already offered candidate without releasing the saved boundary early" in {
    test(new AnsRobBoundary(BundleParams())) { d =>
      zero(d.io.capture)
      zero(d.io.interrupt)
      zero(d.io.target.bits)
      d.io.trap.ready.poke(false.B)
      d.io.target.valid.poke(false.B)
      d.io.flushAccepted.poke(false.B)
      d.io.capture.valid.poke(true.B)
      d.io.capture.bits.cut.poke(17.U)
      d.io.capture.bits.pc.poke(0x1234.U)
      d.io.interrupt.valid.poke(true.B)
      d.io.interrupt.bits.cause.poke(7.U)

      d.io.interrupt.bits.targetPrivilege.poke(3.U)
      d.clock.step()
      d.io.capture.valid.poke(false.B)
      d.io.trap.valid.expect(true.B)
      d.clock.step(16)
      d.io.interrupt.valid.poke(false.B)
      d.io.trap.valid.expect(false.B)
      d.io.flush.valid.expect(true.B)
      d.io.flush.bits.isInterrupt.expect(false.B)
      d.clock.step(16)
      d.io.hold.expect(true.B)
      d.io.flush.bits.target.expect(0x1234.U)
      d.io.flushAccepted.poke(true.B)
      d.clock.step()
      d.io.hold.expect(false.B)
    }
  }

}
