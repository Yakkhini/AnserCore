package ansercore.backend

import chisel3._
import chisel3.util._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero
import ansercore.backend.rob._

class AnsAdjacencyProbe extends Module {
  val io = IO(new Bundle {
    val a        = Input(new DecodedInst())
    val b        = Input(new DecodedInst())
    val adjacent = Output(Bool())
  })
  io.adjacent := AnsRetireGroupingPolicy.adjacent(io.a, io.b)
}

class AnsBundleSlimmingSpec extends AnyFlatSpec with ChiselScalatestTester {
  it should "compare halfword positions without wrapping or crossing dynamic FTQ owners" in {
    test(new AnsAdjacencyProbe) { d =>
      zero(d.io.a); zero(d.io.b)
      d.io.a.commitFtqOffset.poke(2.U); d.io.b.ftqOffset.poke(4.U)
      d.io.adjacent.expect(true.B)
      d.io.a.lastIsRvc.poke(true.B); d.io.adjacent.expect(false.B)
      d.io.b.ftqOffset.poke(3.U); d.io.adjacent.expect(true.B)
      d.io.a.isLastInFtqEntry.poke(true.B); d.io.adjacent.expect(false.B)
      d.io.a.isLastInFtqEntry.poke(false.B)
      d.io.b.ftqPtr.flag.poke(true.B); d.io.adjacent.expect(false.B)
      d.io.b.ftqPtr.flag.poke(false.B)
      d.io.a.commitFtqOffset.poke(7.U); d.io.b.ftqOffset.poke(0.U)
      d.io.adjacent.expect(false.B)
    }
  }

  it should "select the PC-relative flag with the winning exception value" in {
    val p = BundleParams()
    test(new AnsRobExceptionGen(p, AnsRobParams.from(p, 1))) { d =>
      zero(d.io.redirect); zero(d.io.enq); zero(d.io.writeback)
      d.io.retireBase.poke(0.U); d.io.retireCount.poke(0.U)
      d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
      val e = d.io.enq(0)
      e.valid.poke(true.B); e.bits.robIdx.poke(1.U)
      e.bits.exceptionBits.poke((1 << ExceptionBits.illegalInstruction).U)
      e.bits.trapValue.poke(0xdead.U); e.bits.tvalIsPcRelative.poke(false.B)
      d.clock.step(); e.valid.poke(false.B)
      val w = d.io.writeback(0)
      w.valid.poke(true.B); w.bits.robIdx.poke(1.U)
      w.bits.exceptionField.get.poke((1 << ExceptionBits.fetchAccessFault).U)
      w.bits.value.get.poke(0x12345678.U)
      d.io.out.bits.trapValue.expect(0x12345678.U)
      d.io.out.bits.tvalIsPcRelative.expect(false.B)
      d.clock.step(); w.valid.poke(false.B)
      e.valid.poke(true.B); e.bits.exceptionBits.poke((1 << ExceptionBits.fetchPageFault).U)
      e.bits.trapValue.poke(2.U); e.bits.tvalIsPcRelative.poke(true.B)
      d.clock.step(); e.valid.poke(false.B)
      d.io.out.bits.trapValue.expect(2.U); d.io.out.bits.tvalIsPcRelative.expect(true.B)
    }
  }
}
