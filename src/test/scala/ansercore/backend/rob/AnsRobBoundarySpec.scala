package ansercore.backend.rob

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero

class AnsRobBoundarySpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "AnsRobBoundary"
  it should "preserve the flush boundary across trap backpressure and match the single trap response" in {
    test(new AnsRobBoundary(BundleParams())) { d =>
      zero(d.io.capture)
      zero(d.io.interrupt)
      zero(d.io.trapResponse.bits)
      d.io.trapResponse.valid.poke(false.B)
      d.io.trapRequest.ready.poke(false.B)
      d.io.flushAccepted.poke(false.B)
      d.io.capture.valid.poke(true.B)
      d.io.capture.bits.flushStartRobIdx.poke(128.U)
      d.io.capture.bits.pc.poke(0x6002.U)
      d.io.capture.bits.flushStartRobIdx.poke(128.U)
      d.io.capture.bits.pc.poke(0x6002.U)
      d.io.boundaryProtectionActive.expect(true.B)
      d.io.hasSavedBoundary.expect(false.B)
      d.clock.step()
      d.io.capture.valid.poke(false.B)
      d.io.interrupt.valid.poke(true.B)
      d.io.interrupt.bits.cause.poke(7.U)
      d.io.interrupt.bits.targetPrivilege.poke(3.U)
      d.io.trapRequest.valid.expect(true.B)
      d.io.flush.valid.expect(false.B)
      d.clock.step(3)
      d.io.trapRequest.bits.pc.expect(0x6002.U)
      d.io.trapRequest.bits.flushStartRobIdx.expect(128.U)
      d.io.trapRequest.ready.poke(true.B)
      d.io.trapRequest.valid.expect(true.B)
      d.clock.step()
      d.io.trapRequest.valid.expect(false.B)
      d.io.interrupt.valid.poke(false.B)
      d.io.trapResponse.valid.poke(true.B)
      d.io.trapResponse.bits.flushStartRobIdx.poke(128.U)
      d.io.trapResponse.bits.target.poke(0x8000.U)
      d.io.flush.bits.robIdx.expect(128.U)
      d.io.flush.bits.target.expect(0x8000.U)
      d.clock.step(3)
      d.io.hasSavedBoundary.expect(true.B)
      d.io.flushAccepted.poke(true.B)
      d.io.trapResponse.ready.expect(true.B)
      d.clock.step()
      d.io.hasSavedBoundary.expect(false.B)
    }
  }
  it should "restart at the saved successor without trapping when a pending interrupt is withdrawn" in {
    test(new AnsRobBoundary(BundleParams())) { d =>
      zero(d.io.capture)
      zero(d.io.interrupt)
      zero(d.io.trapResponse.bits)
      d.io.trapResponse.valid.poke(false.B)
      d.io.trapRequest.ready.poke(true.B)
      d.io.flushAccepted.poke(false.B)
      d.io.capture.valid.poke(true.B)
      d.io.capture.bits.pc.poke(0x1008.U)
      d.io.capture.bits.flushStartRobIdx.poke(255.U)

      d.clock.step()
      d.io.capture.valid.poke(false.B)
      d.io.trapRequest.valid.expect(false.B)
      d.io.trapRequest.valid.expect(false.B)
      d.io.flush.valid.expect(true.B)
      d.io.flush.bits.target.expect(0x1008.U)
    }
  }
  it should "reselect live candidates before acceptance and keep the accepted flush boundary through long stalls" in {
    test(new AnsRobBoundary(BundleParams())) { d =>
      zero(d.io.capture)
      zero(d.io.interrupt)
      zero(d.io.trapResponse.bits)
      d.io.trapRequest.ready.poke(false.B)
      d.io.trapResponse.valid.poke(false.B)
      d.io.flushAccepted.poke(false.B)
      for (stall <- Seq(0, 1, 6, 16)) {
        d.io.capture.valid.poke(true.B)
        d.io.capture.bits.flushStartRobIdx.poke(9.U)
        d.io.capture.bits.pc.poke(0x8020.U)
        d.io.interrupt.valid.poke(true.B)
        d.io.interrupt.bits.cause.poke(7.U)

        d.io.interrupt.bits.targetPrivilege.poke(3.U)
        d.io.boundaryProtectionActive.expect(true.B)
        d.clock.step()
        d.io.capture.valid.poke(false.B)
        if (stall > 0) d.clock.step(stall)
        d.io.interrupt.bits.cause.poke(1.U)
        d.io.interrupt.bits.targetPrivilege.poke(1.U)
        d.io.trapRequest.bits.cause.expect(1.U)
        d.io.trapRequest.bits.targetPrivilege.expect(1.U)
        d.io.trapRequest.bits.flushStartRobIdx.expect(9.U)
        d.io.trapRequest.bits.pc.expect(0x8020.U)
        d.io.trapRequest.ready.poke(true.B)
        d.clock.step()
        d.io.trapRequest.ready.poke(false.B)
        d.io.interrupt.valid.poke(false.B)
        d.io.trapRequest.valid.expect(false.B)
        d.io.flush.valid.expect(false.B)
        if (stall > 0) d.clock.step(stall)
        d.io.trapResponse.valid.poke(true.B)
        d.io.trapResponse.bits.flushStartRobIdx.poke(9.U)
        d.io.trapResponse.bits.target.poke(0x9000.U)
        d.io.flush.valid.expect(true.B)
        d.io.flush.bits.target.expect(0x9000.U)

        d.io.flush.bits.isInterrupt.expect(true.B)
        if (stall > 0) d.clock.step(stall)
        d.io.boundaryProtectionActive.expect(true.B)
        d.io.trapResponse.ready.expect(false.B)
        d.io.flushAccepted.poke(true.B)
        d.io.trapResponse.ready.expect(true.B)
        d.clock.step()
        d.io.flushAccepted.poke(false.B)
        d.io.trapResponse.valid.poke(false.B)
        d.io.boundaryProtectionActive.expect(false.B)
      }
    }
  }
  it should "withdraw an already offered candidate without releasing the saved boundary early" in {
    test(new AnsRobBoundary(BundleParams())) { d =>
      zero(d.io.capture)
      zero(d.io.interrupt)
      zero(d.io.trapResponse.bits)
      d.io.trapRequest.ready.poke(false.B)
      d.io.trapResponse.valid.poke(false.B)
      d.io.flushAccepted.poke(false.B)
      d.io.capture.valid.poke(true.B)
      d.io.capture.bits.flushStartRobIdx.poke(17.U)
      d.io.capture.bits.pc.poke(0x1234.U)
      d.io.interrupt.valid.poke(true.B)
      d.io.interrupt.bits.cause.poke(7.U)

      d.io.interrupt.bits.targetPrivilege.poke(3.U)
      d.clock.step()
      d.io.capture.valid.poke(false.B)
      d.io.trapRequest.valid.expect(true.B)
      d.clock.step(16)
      d.io.interrupt.valid.poke(false.B)
      d.io.trapRequest.valid.expect(false.B)
      d.io.flush.valid.expect(true.B)
      d.io.flush.bits.isInterrupt.expect(false.B)
      d.clock.step(16)
      d.io.boundaryProtectionActive.expect(true.B)
      d.io.flush.bits.target.expect(0x1234.U)
      d.io.flushAccepted.poke(true.B)
      d.clock.step()
      d.io.boundaryProtectionActive.expect(false.B)
    }
  }

}
