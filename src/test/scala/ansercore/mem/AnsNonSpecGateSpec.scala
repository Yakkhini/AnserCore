package ansercore.mem

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero

class AnsNonSpecGateSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "AnsNonSpecGate"
  it should "grant only the head and hold ownership through a delayed irreversible operation" in {
    test(new AnsNonSpecGate(BundleParams())) { d =>
      zero(d.io.flush); zero(d.io.done); zero(d.io.request.bits)
      d.io.head.valid.poke(true.B); d.io.head.bits.poke(127.U)
      d.io.request.valid.poke(true.B); d.io.request.bits.robIdx.poke(128.U)
      d.io.request.ready.expect(false.B)
      d.io.request.bits.robIdx.poke(127.U); d.io.request.ready.expect(true.B)
      d.clock.step(); d.io.busy.expect(true.B); d.io.request.ready.expect(false.B)
      d.clock.step(5); d.io.busy.expect(true.B)
      d.io.done.valid.poke(true.B); d.io.done.bits.robIdx.poke(127.U)
      d.clock.step(); d.io.done.valid.poke(false.B); d.io.busy.expect(false.B)
      d.io.request.ready.expect(false.B) // A completed owner cannot repeat the device transaction.
      d.io.head.bits.poke(128.U); d.io.request.bits.robIdx.poke(128.U)
      d.io.request.ready.expect(true.B)
      d.io.head.valid.poke(false.B); d.io.request.ready.expect(false.B)
    }
  }

  it should "grant a new allocation at the same ROB index after a terminal fault is flushed" in {
    test(new AnsNonSpecGate(BundleParams())) { d =>
      zero(d.io.flush); zero(d.io.done); zero(d.io.request.bits); zero(d.io.head)
      d.io.request.valid.poke(false.B)
      for (index <- Seq(9, 127, 128, 255)) {
        d.io.head.valid.poke(true.B); d.io.head.bits.poke(index.U)
        d.io.request.valid.poke(true.B); d.io.request.bits.robIdx.poke(index.U)
        d.io.request.ready.expect(true.B); d.clock.step()
        d.io.request.valid.poke(false.B)
        d.io.done.valid.poke(true.B); d.io.done.bits.robIdx.poke(index.U)
        d.clock.step(); d.io.done.valid.poke(false.B)
        d.io.busy.expect(false.B); d.io.request.ready.expect(false.B)

        // The faulting instruction does not retire, so recovery never exposes a different head.
        d.io.head.valid.poke(false.B)
        d.io.flush.valid.poke(true.B); d.io.flush.bits.robIdx.poke(index.U)
        d.io.flush.bits.flushItself.poke(true.B)
        d.clock.step(); d.io.flush.valid.poke(false.B); d.clock.step(20)
        d.io.head.valid.poke(true.B); d.io.request.valid.poke(true.B)
        d.io.request.ready.expect(true.B); d.clock.step()
        d.io.busy.expect(true.B); d.io.request.ready.expect(false.B)
        d.io.done.valid.poke(true.B); d.clock.step(); d.io.done.valid.poke(false.B)
        d.io.request.ready.expect(false.B)
        d.io.request.valid.poke(false.B)
      }
    }
  }

  it should "retain duplicate protection through temporary stalls and redirects that preserve the owner" in {
    test(new AnsNonSpecGate(BundleParams())) { d =>
      zero(d.io.flush); zero(d.io.done); zero(d.io.request.bits)
      d.io.head.valid.poke(true.B); d.io.head.bits.poke(255.U)
      d.io.request.valid.poke(true.B); d.io.request.bits.robIdx.poke(255.U)
      d.io.request.ready.expect(true.B); d.clock.step()
      for (completed <- Seq(false, true)) {
        if (completed) {
          d.io.done.valid.poke(true.B); d.io.done.bits.robIdx.poke(255.U)
          d.clock.step(); d.io.done.valid.poke(false.B)
        }
        d.io.head.valid.poke(false.B); d.clock.step(3)
        d.io.head.valid.poke(true.B); d.io.request.ready.expect(false.B)
        // A younger redirect across pointer wrap must not clear the owner's record.
        d.io.flush.valid.poke(true.B); d.io.flush.bits.robIdx.poke(0.U)
        d.io.flush.bits.flushItself.poke(true.B); d.clock.step()
        // flushAfter at the owner also keeps its allocation.
        d.io.flush.bits.robIdx.poke(255.U); d.io.flush.bits.flushItself.poke(false.B)
        d.clock.step()
        // An invalid matching flush is not an event.
        d.io.flush.valid.poke(false.B); d.io.flush.bits.flushItself.poke(true.B)
        d.clock.step(); d.io.request.ready.expect(false.B); d.io.busy.expect((!completed).B)
      }
    }
  }

  it should "reject cancellation of an irreversible transaction that has not finished" in {
    val error = intercept[ChiselAssertionError] {
      test(new AnsNonSpecGate(BundleParams())) { d =>
        zero(d.io.flush); zero(d.io.done); zero(d.io.request.bits)
        d.io.head.valid.poke(true.B); d.io.head.bits.poke(9.U)
        d.io.request.valid.poke(true.B); d.io.request.bits.robIdx.poke(9.U)
        d.clock.step(); d.io.request.valid.poke(false.B)
        d.io.flush.valid.poke(true.B); d.io.flush.bits.robIdx.poke(9.U)
        d.io.flush.bits.flushItself.poke(true.B)
        d.clock.step()
      }
    }
    error.getMessage should include("assertion")
  }

  behavior of "AnsMaintenanceAdapter"
  it should "wait for head ownership and a terminal service response under backpressure" in {
    test(new AnsMaintenanceAdapter(BundleParams())) { d =>
      zero(d.io.head); zero(d.io.in.bits); zero(d.io.response.bits)
      d.io.in.valid.poke(true.B); d.io.in.bits.robIdx.poke(9.U)
      d.io.request.ready.poke(false.B); d.io.response.valid.poke(false.B)
      d.io.result.ready.poke(false.B)
      d.io.head.valid.poke(true.B); d.io.head.bits.poke(8.U)
      d.io.request.valid.expect(false.B); d.io.in.ready.expect(false.B)
      d.io.head.bits.poke(9.U); d.io.request.valid.expect(true.B)
      d.clock.step(3); d.io.result.valid.expect(false.B)
      d.io.request.ready.poke(true.B); d.io.in.ready.expect(true.B)
      d.clock.step(); d.io.in.valid.poke(false.B)
      d.clock.step(5); d.io.result.valid.expect(false.B)
      d.io.response.bits.robIdx.poke(9.U); d.io.response.valid.poke(true.B)
      for (_ <- 0 until 3) {
        d.io.result.valid.expect(true.B); d.io.result.bits.robIdx.expect(9.U)
        d.io.result.bits.commitSelfFlush.expect(true.B)
        d.io.result.bits.intWen.expect(false.B); d.io.result.bits.fpField shouldBe empty
        d.io.response.ready.expect(false.B); d.clock.step()
      }
      d.io.result.ready.poke(true.B); d.clock.step(); d.io.response.valid.poke(false.B)
      d.io.result.valid.expect(false.B)
      d.io.head.bits.poke(10.U); d.io.in.bits.robIdx.poke(10.U); d.io.in.valid.poke(true.B)
      d.clock.step(); d.io.in.valid.poke(false.B)
      d.io.response.bits.robIdx.poke(10.U)
      d.io.response.bits.exceptionBits.poke((1 << ExceptionBits.storeAccessFault).U)
      d.io.response.bits.trapValue.poke(0x4000.U); d.io.response.valid.poke(true.B)
      d.io.result.bits.exception.get.expect((1 << ExceptionBits.storeAccessFault).U)
      d.io.result.bits.commitSelfFlush.expect(false.B); d.io.result.bits.trapValue.expect(0x4000.U)
      d.clock.step(); d.io.response.valid.poke(false.B); d.io.result.valid.expect(false.B)
    }
  }
}
