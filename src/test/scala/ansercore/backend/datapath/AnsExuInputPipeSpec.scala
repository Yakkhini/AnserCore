package ansercore.backend.datapath

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import ansercore.backend.Bundles._
import ansercore.backend.issue.{AnsIssueParams, IssueTestUtils}
import IssueTestUtils.zero

/** Exercises projection and the typed operand latch through the original stimulus vocabulary. */
class AnsExuInputPipeFixture(p: BundleParams, e: ansercore.backend.issue.AnsExuParams) extends Module {
  val pipe = Module(new AnsExuInputPipe(p, e))
  val io   = IO(new Bundle {
    val in            = Flipped(chisel3.util.Decoupled(new ExuInput(p, ExecutionUnitParams(numRegSrc = p.numSrc))))
    val frm           = Input(UInt(3.W))
    val flush         = Input(chisel3.util.Valid(new ansercore.backend.rename.AnsRenameRedirect(p)))
    val out           = chisel3.util.Decoupled(chiselTypeOf(pipe.io.out.bits))
    val uncertainOut  =
      chisel3.util.MixedVec(pipe.io.uncertainOut.map(x => chisel3.util.Decoupled(chiselTypeOf(x.bits))))
    val uncertainBusy = Output(UInt(FuType.width.W))
  })
  io.in.ready := ansercore.backend.exu.AnsExecRouting(
    io.in.bits,
    io.in.valid,
    io.frm,
    e,
    pipe.io.in,
    pipe.io.uncertainIn.toSeq,
  )
  pipe.io.flush := io.flush
  io.out        <> pipe.io.out; io.uncertainOut <> pipe.io.uncertainOut; io.uncertainBusy := pipe.io.uncertainBusy
}

class AnsExuInputPipeSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "AnsExuInputPipe"

  it should "not accept a second uncertain operation while the pipe is draining" in {
    // MUL0 supports fixed MUL and uncertain DIV concurrently.
    test(new AnsExuInputPipeFixture(BundleParams(), AnsIssueParams.exuByIndex(AnsIssueParams.exuIdxOf("MUL0")))) {
      dut =>
        dut.io.frm.poke(0.U)
        dut.io.uncertainOut.foreach(_.ready.poke(false.B)); zero(dut.io.flush)
        dut.io.in.valid.poke(false.B)
        zero(dut.io.in.bits)
        dut.io.out.ready.poke(true.B)
        dut.reset.poke(true.B)
        dut.clock.step(2)
        dut.reset.poke(false.B)
        dut.clock.step(2)

        dut.io.uncertainOut(0).ready.poke(true.B)
        // The first DIV enters the pipe.
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.fuType.poke(FuType.div.U)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.uncertainOut(0).valid.expect(true.B)

        // Reject a second DIV while the pipe drains the first DIV.
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.fuType.poke(FuType.div.U)
        dut.io.in.ready.expect(false.B)

        // Fixed MUL can still pass through the draining pipe.
        dut.io.in.bits.fuType.poke(FuType.mul.U)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.localFu.get.expect(0.U)
    }
  }

  it should "hold a complete uncertain request while fixed requests pass on consecutive cycles" in {
    test(new AnsExuInputPipeFixture(BundleParams(), AnsIssueParams.exuByIndex(1))) { dut =>
      dut.io.frm.poke(0.U)
      dut.io.uncertainOut.foreach(_.ready.poke(false.B)); zero(dut.io.flush); zero(dut.io.in.bits);
      dut.io.in.valid.poke(false.B); dut.io.out.ready.poke(false.B)
      dut.reset.poke(true.B); dut.clock.step(); dut.reset.poke(false.B)
      dut.io.in.valid.poke(true.B); dut.io.in.bits.fuType.poke(FuType.div.U)
      dut.io.in.bits.robIdx.poke(3.U); dut.io.in.bits.src(0).poke(123.U)
      dut.io.in.bits.src(1).poke(456.U); dut.clock.step()
      dut.io.in.valid.poke(false.B); dut.io.uncertainBusy.expect(FuType.div.U)
      dut.clock.step(3)
      for (r <- 4 to 6) {
        dut.io.in.valid.poke(true.B); dut.io.in.bits.fuType.poke(FuType.mul.U)
        dut.io.in.bits.robIdx.poke(r.U); dut.io.in.bits.src(0).poke(r.U)
        dut.io.in.ready.expect(true.B)
        if (r > 4) dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.bits.robIdx.expect(r.U); dut.io.uncertainBusy.expect(FuType.div.U)
      }
      dut.io.in.valid.poke(false.B); dut.clock.step(); dut.io.uncertainOut(0).bits.robIdx.expect(3.U)
      dut.io.uncertainOut(0).bits.src.get(0).expect(123.U); dut.io.uncertainOut(0).bits.src.get(1).expect(456.U)
      dut.io.uncertainOut(0).ready.poke(true.B)
      dut.clock.step(); dut.io.uncertainBusy.expect(0.U)
    }
  }

  it should "flush each input slot by its own ROB identity" in {
    test(new AnsExuInputPipeFixture(BundleParams(), AnsIssueParams.exuByIndex(1))) { dut =>
      dut.io.frm.poke(0.U)
      dut.io.uncertainOut.foreach(_.ready.poke(false.B)); zero(dut.io.flush); zero(dut.io.in.bits);
      dut.io.in.valid.poke(false.B); dut.io.out.ready.poke(false.B)
      dut.reset.poke(true.B); dut.clock.step(); dut.reset.poke(false.B)
      dut.io.in.valid.poke(true.B); dut.io.in.bits.fuType.poke(FuType.div.U)
      dut.io.in.bits.robIdx.poke(3.U); dut.clock.step(); dut.io.in.valid.poke(false.B)
      dut.io.flush.valid.poke(true.B); dut.io.flush.bits.robIdx.poke(4.U)
      dut.io.uncertainBusy.expect(FuType.div.U)
      dut.clock.step(); dut.io.flush.bits.robIdx.poke(3.U); dut.io.flush.bits.flushItself.poke(true.B)
      dut.io.uncertainOut(0).valid.expect(false.B); dut.clock.step(); zero(dut.io.flush)
      dut.io.uncertainOut(0).valid.expect(false.B); dut.io.uncertainBusy.expect(0.U)
    }
  }

  it should "hold DIV and CSR requests independently with complete operands and conservative refill" in {
    test(new AnsExuInputPipeFixture(BundleParams(), AnsIssueParams.exuByIndex(1))) { d =>
      d.io.frm.poke(0.U)
      zero(d.io.flush); zero(d.io.in.bits); d.io.in.valid.poke(false.B)
      d.io.out.ready.poke(true.B); d.io.uncertainOut.foreach(_.ready.poke(false.B))
      d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
      for ((fu, i) <- Seq(FuType.div, FuType.csr).zipWithIndex) {
        d.io.in.valid.poke(true.B); d.io.in.bits.fuType.poke(fu.U)
        d.io.in.bits.robIdx.poke((i + 1).U); d.io.in.bits.src(0).poke((100 + i).U)
        d.io.in.bits.pdest.poke((20 + i).U); d.io.in.bits.commitSelfFlush.poke((i == 1).B)
        d.io.in.ready.expect(true.B); d.clock.step()
      }
      d.io.in.bits.fuType.poke(FuType.fence.U); d.io.in.ready.expect(false.B)
      d.io.uncertainBusy.expect((FuType.div | FuType.csr | FuType.fence).U)
      for ((out, i) <- d.io.uncertainOut.zipWithIndex) {
        out.valid.expect(true.B); out.bits.robIdx.expect((i + 1).U)
        if (i == 0) {
          out.bits.src.get(0).expect(100.U); out.bits.pdest.get.expect(20.U)
        } else {
          val body = out.bits.controlBody.get.peek().litValue
          ((body >> 41) & ((BigInt(1) << 64) - 1)) shouldBe BigInt(101)
          ((body >> 1) & 255) shouldBe BigInt(21)
        }
      }
      d.io.uncertainOut(1).ready.poke(true.B); d.io.in.ready.expect(false.B)
      d.clock.step(); d.io.in.ready.expect(true.B)
      d.io.in.valid.poke(false.B)
      d.io.uncertainBusy.expect(FuType.div.U)
    }
  }

  it should "assert if a fixed EXU input is refused" in {
    assertThrows[chiseltest.ChiselAssertionError] {
      test(new AnsExuInputPipeFixture(BundleParams(), AnsIssueParams.exuByIndex(0))) { dut =>
        dut.io.frm.poke(0.U)
        dut.io.uncertainOut.foreach(_.ready.poke(false.B)); zero(dut.io.flush); zero(dut.io.in.bits);
        dut.io.in.valid.poke(false.B); dut.io.out.ready.poke(false.B)
        dut.reset.poke(true.B); dut.clock.step(); dut.reset.poke(false.B)
        dut.io.in.valid.poke(true.B); dut.io.in.bits.fuType.poke(FuType.alu.U)
        dut.clock.step(); dut.io.in.valid.poke(false.B); dut.clock.step()
      }
    }
  }
  it should "retain fence operands and x0 semantics in the compact control union" in {
    test(new AnsExuInputPipeFixture(BundleParams(), AnsIssueParams.exuByIndex(1))) { d =>
      zero(d.io.flush); zero(d.io.in.bits); d.io.frm.poke(0.U)
      d.io.in.valid.poke(false.B); d.io.out.ready.poke(true.B)
      d.io.uncertainOut.foreach(_.ready.poke(false.B))
      d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
      d.io.in.valid.poke(true.B); d.io.in.bits.fuType.poke(FuType.fence.U)
      d.io.in.bits.src(0).poke(0.U); d.io.in.bits.src(1).poke(0xabc.U)
      // rs1=x5 has value zero; it must not become architectural x0.
      val raw  = (BigInt(0xabc) << 20) | (5 << 15) | 0x0f
      d.io.in.bits.instr.poke(raw.U)
      d.clock.step(); d.io.in.valid.poke(false.B); zero(d.io.in.bits); d.clock.step(3)
      val out  = d.io.uncertainOut(1)
      out.valid.expect(true.B); out.bits.controlIsFence.get.expect(true.B)
      val body = out.bits.controlBody.get.peek().litValue
      (body >> 78) shouldBe BigInt(0)
      ((body >> 14) & ((BigInt(1) << 64) - 1)) shouldBe BigInt(0xabc)
      ((body >> 2) & 4095) shouldBe BigInt(0xabc)
      (body & 2) shouldBe BigInt(0)
    }
  }

}
