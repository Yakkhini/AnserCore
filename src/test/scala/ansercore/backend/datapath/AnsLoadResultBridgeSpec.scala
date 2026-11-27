package ansercore.backend.datapath

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import ansercore.backend.Bundles.BundleParams
import ansercore.backend.issue.IssueTestUtils.zero

class AnsLoadResultBridgeSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private val params = BundleParams()

  private def initialize(dut: AnsLoadResultBridge): Unit = {
    zero(dut.io.flush)
    zero(dut.io.wakeup)
    zero(dut.io.cancel)
    zero(dut.io.result)
    dut.reset.poke(true.B)
    dut.clock.step(2)
    dut.reset.poke(false.B)
  }

  private def notifyWakeup(dut: AnsLoadResultBridge): Unit = {
    dut.io.wakeup(0).valid.poke(true.B)
    dut.io.wakeup(0).bits.robIdx.poke(5.U)
    dut.io.wakeup(0).bits.robUopIdx.poke(2.U)
    dut.io.wakeup(0).bits.pdest.poke(19.U)
    dut.clock.step()
    dut.io.wakeup(0).valid.poke(false.B)
    dut.clock.step(2)
  }

  it should "forward a result that matches the three-cycle load wakeup identity" in {
    test(new AnsLoadResultBridge(params)) { dut =>
      initialize(dut)
      notifyWakeup(dut)

      val result = dut.io.result(0)
      result.valid.poke(true.B)
      result.bits.robIdx.poke(5.U)
      result.bits.robUopIdx.poke(2.U)
      result.bits.pdest.poke(19.U)
      result.bits.data.poke("h12345678".U)
      result.bits.intWen.poke(true.B)

      dut.io.forward(0).valid.expect(true.B)
      dut.io.forward(0).bits.robIdx.expect(5.U)
      dut.io.forward(0).bits.robUopIdx.expect(2.U)
      dut.io.forward(0).bits.pdest.expect(19.U)
      dut.io.forward(0).bits.data(0).expect("h12345678".U)
    }
  }

  it should "allow a second-cycle cancel instead of requiring a result" in {
    test(new AnsLoadResultBridge(params)) { dut =>
      initialize(dut)
      notifyWakeup(dut)

      dut.io.cancel(0).second.poke(true.B)
      dut.io.forward(0).valid.expect(false.B)
    }
  }
}
