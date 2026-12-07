package ansercore.backend.exu

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import ansercore.backend.Bundles._
import ansercore.backend.issue.AnsIssueParams
import ansercore.backend.issue.IssueTestUtils.zero

class AnsExuStubSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "AnsExuBlockStub"

  it should "flush a held uncertain result by its own robIdx" in {
    test(new AnsExuBlockStub()) { dut =>
      dut.io.uncertainIn.foreach { in => in.valid.poke(false.B); zero(in.bits) };
      dut.io.uncertainOut.ready.poke(false.B); zero(dut.io.flush)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      dut.clock.step(2)

      dut.io.in.foreach { in =>
        in.valid.poke(false.B)
        zero(in.bits)
      }
      dut.io.outReady.foreach(_.poke(true.B))

      val mul0 = AnsIssueParams.exuIdxOf("MUL0")
      // MUL0 DIV enters and holds its uncertain slot.
      dut.io.outReady(mul0).poke(false.B)
      dut.io.uncertainIn(0).valid.poke(true.B)
      dut.io.uncertainIn(0).bits.wen.get.poke(true.B)
      dut.io.uncertainIn(0).bits.pdest.get.poke(5.U)
      dut.io.uncertainIn(0).bits.robIdx.poke(2.U)
      dut.io.uncertainIn(0).ready.expect(true.B)
      dut.clock.step()
      dut.io.uncertainIn(0).valid.poke(false.B)
      dut.io.uncertainBusy(mul0).expect(FuType.div.U)
      dut.io.uncertainOut.valid.expect(true.B)

      // A redirect flushing this result must clear the slot even under output backpressure, preventing resurrection.
      dut.io.flush.valid.poke(true.B)
      dut.io.flush.bits.robIdx.poke(2.U)
      dut.io.flush.bits.flushItself.poke(true.B)
      dut.io.uncertainBusy(mul0).expect(0.U)
      dut.io.uncertainOut.valid.expect(false.B)
      dut.clock.step()
      dut.io.flush.valid.poke(false.B)
      dut.io.uncertainOut.valid.expect(false.B)
      dut.io.uncertainBusy(mul0).expect(0.U)
    }
  }

  it should "replace a flushed uncertain result with a surviving older request" in {
    test(new AnsExuBlockStub()) { dut =>
      dut.io.uncertainIn.foreach { in => in.valid.poke(false.B); zero(in.bits) };
      dut.io.uncertainOut.ready.poke(false.B); zero(dut.io.flush)
      dut.io.in.foreach { in => in.valid.poke(false.B); zero(in.bits) }
      dut.io.outReady.foreach(_.poke(true.B))
      dut.reset.poke(true.B); dut.clock.step(); dut.reset.poke(false.B)
      val in = dut.io.uncertainIn(0)
      dut.io.outReady(1).poke(false.B)
      in.valid.poke(true.B); in.bits.robIdx.poke(5.U)
      dut.clock.step()
      dut.io.flush.valid.poke(true.B); dut.io.flush.bits.robIdx.poke(5.U)
      dut.io.flush.bits.flushItself.poke(true.B)
      in.bits.robIdx.poke(3.U); in.bits.src.get(0).poke(9.U); in.bits.src.get(1).poke(4.U)
      in.ready.expect(true.B); dut.clock.step(); in.valid.poke(false.B); zero(dut.io.flush)
      dut.io.uncertainOut.valid.expect(true.B); dut.io.uncertainOut.bits.robIdx.expect(3.U)
      dut.io.uncertainOut.bits.data(0).expect(13.U)
    }
  }

  it should "assert when a fixed result cannot obtain its write port" in {
    assertThrows[chiseltest.ChiselAssertionError] {
      test(new AnsExuBlockStub()) { dut =>
        dut.io.uncertainIn.foreach { in => in.valid.poke(false.B); zero(in.bits) };
        dut.io.uncertainOut.ready.poke(false.B); zero(dut.io.flush);
        dut.io.in.foreach { in => in.valid.poke(false.B); zero(in.bits) }
        dut.io.outReady.foreach(_.poke(true.B))
        dut.reset.poke(true.B); dut.clock.step(); dut.reset.poke(false.B)
        dut.io.in(0).valid.poke(true.B);
        dut.io.outReady(0).poke(false.B); dut.clock.step()
      }
    }
  }
  it should "complete a held DIV alongside consecutive fixed results" in {
    test(new AnsExuBlockStub()) { dut =>
      zero(dut.io.flush)
      (dut.io.in ++ dut.io.uncertainIn).foreach { in => in.valid.poke(false.B); zero(in.bits) }
      dut.io.outReady.foreach(_.poke(true.B)); dut.io.uncertainOut.ready.poke(false.B)
      dut.reset.poke(true.B); dut.clock.step(); dut.reset.poke(false.B)
      val div = dut.io.uncertainIn(0)
      div.valid.poke(true.B); div.bits.robIdx.poke(1.U)
      div.bits.wen.get.poke(true.B); div.bits.src.get(0).poke(9.U); div.bits.src.get(1).poke(4.U)
      div.bits.pdest.get.poke(17.U)
      dut.clock.step(); div.valid.poke(false.B)
      val in  = dut.io.in(1)
      in.valid.poke(true.B); in.bits.robIdx.poke(2.U); dut.clock.step()
      in.bits.robIdx.poke(3.U); dut.clock.step(); in.valid.poke(false.B)
      dut.io.out(1).bits.robIdx.expect(2.U)
      dut.io.uncertainOut.valid.expect(true.B); dut.io.uncertainOut.bits.robIdx.expect(1.U)
      dut.io.uncertainOut.bits.commitSelfFlush.expect(false.B); dut.io.uncertainOut.bits.pdest.expect(17.U)
      dut.io.uncertainOut.bits.data(0).expect(13.U)
      dut.io.uncertainOut.ready.poke(true.B); dut.clock.step()
      dut.io.out(1).bits.robIdx.expect(3.U); dut.io.uncertainOut.valid.expect(false.B)
    }
  }
  it should "report actual jump and branch successors independently of prediction" in {
    test(new AnsExuBlockStub()) { d =>
      zero(d.io.flush); d.io.control.ready.poke(false.B)
      d.io.controlResult.valid.poke(false.B); zero(d.io.controlResult.bits)
      (d.io.in ++ d.io.uncertainIn).foreach { in => in.valid.poke(false.B); zero(in.bits) }
      d.io.outReady.foreach(_.poke(true.B)); d.io.uncertainOut.ready.poke(true.B)
      def check(
        fu:                Int,
        op:                UInt,
        immType:           Int,
        imm:               Int,
        a:                 BigInt,
        b:                 BigInt,
        target:            BigInt,
        correctPrediction: Boolean,
        taken:             Boolean = true,
        directionMismatch: Boolean = false,
      ): Unit                     = {
        val port       = AnsIssueParams.allExus.indexWhere(_.fuTypes.contains(fu))
        port should be >= 0
        val in         = d.io.in(port)
        zero(in.bits)
        in.bits.localFu.get.poke((if (fu == FuType.jmp) 1 else 0).U); in.bits.op.get.poke(op)
        in.bits.imm.get.poke(imm.U)
        in.bits.src.get(0).poke(a.U); in.bits.src.get(1).poke(b.U)
        in.bits.pc.get.poke(0x1000.U); in.bits.isRvc.get.poke(true.B)
        val prediction = in.bits.prediction.get
        prediction.valid.poke(true.B)
        prediction.taken.poke((taken ^ directionMismatch).B)
        prediction.target.poke((if (correctPrediction) target else target ^ 0x20).U)
        in.valid.poke(true.B)
        var seen       = 0
        for (_ <- 0 until 8) {
          if (d.io.out(port).valid.peek().litToBoolean) {
            seen += 1
            d.io.out(port).bits.branchTarget.get.expect(target.U)
            if (fu == FuType.jmp) d.io.out(port).bits.data(0).expect(0x1002.U)
            d.io.out(port).bits.branchTaken.get.expect(taken.B)
            d.io.out(port).bits.branchAccessFault.get.expect(((target >> 48) != 0).B)
            d.io
              .out(port)
              .bits
              .branchRedirect
              .get
              .expect((!correctPrediction || directionMismatch || (target >> 48) != 0).B)
          }
          d.clock.step(); in.valid.poke(false.B)
        }
        seen shouldBe 1
      }
      check(FuType.jmp, JumpOpType.jal, ImmType.j, 8, 0, 0, 0x1010, true)
      check(FuType.jmp, JumpOpType.jalr, ImmType.i, 0xfff, 0x2002, 0, 0x2000, false)
      check(FuType.brh, BRUOpType.beq, ImmType.b, 8, 5, 5, 0x1010, true)
      check(FuType.brh, BRUOpType.bne, ImmType.b, 8, 5, 5, 0x1002, false, taken                     = false)
      check(FuType.brh, BRUOpType.blt, ImmType.b, 8, (BigInt(1) << 64) - 1, 1, 0x1010, true)
      check(FuType.brh, BRUOpType.bltu, ImmType.b, 8, (BigInt(1) << 64) - 1, 1, 0x1002, true, taken = false)
      check(FuType.brh, BRUOpType.beq, ImmType.b, 1, 5, 5, 0x1002, true, directionMismatch          = true)
      val bad                     = BigInt("0001000000001000", 16)
      check(FuType.jmp, JumpOpType.jalr, ImmType.i, 0, bad, 0, bad, true)
    }
  }

}
