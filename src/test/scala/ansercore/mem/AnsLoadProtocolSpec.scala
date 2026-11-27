package ansercore.mem

import ansercore.backend.datapath.AnsLoadResultBridge
import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.Bundles._
import ansercore.backend.dispatch.AnsBusyTable
import ansercore.backend.issue.IssueTestUtils.zero

class AnsLoadProtocolSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "load early wakeup contract"
  it should "require C3 data or cancellation and keep adjacent predictions separate" in {
    test(new AnsLoadResultBridge(BundleParams())) { d =>
      Seq(d.io.flush, d.io.wakeup, d.io.result, d.io.cancel).foreach(zero)
      d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
      def wake(lane: Int, rob: Int): Unit   = {
        val w = d.io.wakeup(lane)
        w.valid.poke(true.B); w.bits.robIdx.poke(rob.U); w.bits.pdest.poke((rob + 10).U)
      }
      def result(lane: Int, rob: Int): Unit = {
        val w = d.io.result(lane)
        w.valid.poke(true.B); w.bits.robIdx.poke(rob.U); w.bits.pdest.poke((rob + 10).U)
        w.bits.intWen.poke(true.B); w.bits.data.poke((100 + rob).U)
      }
      wake(0, 1); wake(1, 2); d.clock.step()
      wake(0, 3); zero(d.io.wakeup(1)); d.clock.step()
      zero(d.io.wakeup); d.clock.step()
      d.io.cancel(0).second.poke(true.B); result(1, 2)
      d.io.forward(0).valid.expect(false.B); d.io.forward(1).bits.data(0).expect(102.U)
      d.clock.step(); zero(d.io.cancel); zero(d.io.result)
      result(0, 3); d.io.forward(0).valid.expect(true.B); d.clock.step(); zero(d.io.result)
      wake(0, 4); d.clock.step(); zero(d.io.wakeup)
      d.io.flush.valid.poke(true.B); d.io.flush.bits.robIdx.poke(4.U); d.io.flush.bits.flushItself.poke(true.B)
      d.clock.step(); zero(d.io.flush); d.clock.step(4)
      // Non-predictable exception results never become forwarding data.
      result(0, 5); d.io.result(0).bits.exceptionBits.poke(1.U)
      d.io.forward(0).valid.expect(false.B)
    }
  }

  for (wrongIdentity <- Seq(false, true)) {
    it should s"reject a missing or mismatched C3 result (wrong identity=$wrongIdentity)" in {
      assertThrows[ChiselAssertionError] {
        test(new AnsLoadResultBridge(BundleParams())) { d =>
          Seq(d.io.flush, d.io.wakeup, d.io.result, d.io.cancel).foreach(zero)
          d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
          d.io.wakeup(0).valid.poke(true.B); d.io.wakeup(0).bits.robIdx.poke(1.U)
          d.clock.step(); zero(d.io.wakeup); d.clock.step(2)
          if (wrongIdentity) {
            d.io.result(0).valid.poke(true.B); d.io.result(0).bits.intWen.poke(true.B)
            d.io.result(0).bits.robIdx.poke(2.U)
          }
          d.clock.step()
        }
      }
    }
  }

  it should "seed Dispatch load roots once and cancel the old age without killing a new same-lane wakeup" in {
    test(
      new AnsBusyTable(
        BundleParams(physicalRegWidth = 4),
        2,
        16,
        1,
        1,
        2,
        1,
        isInt           = true,
        wakeupLoadLanes = Seq(Some(0)),
      )
    ) { d =>
      Seq(d.io.allocPregs, d.io.wbPregs, d.io.wakeUp, d.io.ldCancel, d.io.cancel).foreach(zero)
      d.io.read(0).req.poke(5.U); d.io.read(1).req.poke(6.U)
      d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
      for ((a, reg) <- d.io.allocPregs.zip(Seq(5, 6))) { a.valid.poke(true.B); a.bits.poke(reg.U) }
      d.clock.step(); zero(d.io.allocPregs)
      val w = d.io.wakeUp(0)
      w.valid.poke(true.B); w.bits.rfWen.poke(true.B); w.bits.pdest.poke(5.U)
      d.clock.step(); w.valid.poke(false.B)
      d.io.read(0).loadDependency(0).expect(1.U)
      d.clock.step(); d.io.read(0).loadDependency(0).expect(2.U)
      w.valid.poke(true.B); w.bits.pdest.poke(6.U); d.io.ldCancel(0).second.poke(true.B)
      d.io.read(0).busy.expect(true.B)
      d.clock.step(); zero(d.io.ldCancel); w.valid.poke(false.B)
      d.io.read(0).busy.expect(true.B); d.io.read(1).busy.expect(false.B)
      d.io.read(1).loadDependency(0).expect(1.U)
      d.io.wbPregs(0).valid.poke(true.B); d.io.wbPregs(0).bits.poke(5.U)
      d.clock.step(); d.io.read(0).busy.expect(false.B)
    }
  }
}
