package ansercore.backend.datapath

import chisel3._
import chisel3.util._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero
import ansercore.utils._

private class AddressProbe extends Module {
  val io     = IO(new Bundle {
    val in        = Input(UInt(64.W))
    val expanded  = Output(UInt(64.W))
    val compact   = Output(UInt(48.W))
    val fits      = Output(Bool())
    val bareFault = Output(Bool())
    val sv39Fault = Output(Bool())
    val sv48Fault = Output(Bool())
  })
  val packed = AnsAddress.pack(io.in)
  io.expanded  := packed.expand; io.compact := packed.asUInt
  io.fits      := AnsAddress.canPack(io.in)
  io.bareFault := AnsAddress.bareFault(io.in)
  io.sv39Fault := AnsAddress.pageFault(io.in, 39)
  io.sv48Fault := AnsAddress.pageFault(io.in, 48)
}

class AnsPcTargetMemSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private def ptr(p: FtqPtr, n: Int): Unit                                                              = {
    p.value.poke((n % p.params.ftqEntries).U); p.flag.poke((n >= p.params.ftqEntries).B)
  }
  private def init(d: AnsPcTargetMem): Unit                                                             = {
    zero(d.io.publish.bits); d.io.publish.valid.poke(false.B)
    zero(d.io.redirect); zero(d.io.retire); zero(d.io.xretTarget)
    d.io.read.foreach { r => r.valid.poke(false.B); zero(r.ftqPtr); zero(r.ftqOffset) }
    d.io.bju.valid.poke(false.B); zero(d.io.bju.ftqPtr); zero(d.io.bju.ftqOffset); d.io.bju.isRvc.poke(false.B)
    d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
  }
  private def publish(
    d:     AnsPcTargetMem,
    n:     Int,
    base:  BigInt,
    end:   Int            = 6,
    next:  Option[BigInt] = None,
    taken: Boolean        = false,
    fault: Boolean        = false,
  ): Unit                                                                                               = {
    val p = d.io.publish.bits
    zero(p); ptr(p.ftqPtr, n); p.base.poke(base.U); p.endOffset.poke(end.U)
    p.endTaken.poke(taken.B); p.predictedNextPc.poke(next.getOrElse(base + end * 2 + 4).U)
    p.fetchFaultOnly.poke(fault.B)
    d.io.publish.valid.poke(true.B); d.io.publish.ready.expect(true.B)
    d.clock.step(); d.io.publish.valid.poke(false.B)
  }
  private def query(d: AnsPcTargetMem, n: Int, offset: Int, successor: Boolean, expected: BigInt): Unit = {
    val q = d.io.retire
    zero(q); q.valid.poke(true.B); ptr(q.bits.ftqPtr, n); q.bits.ftqOffset.poke(offset.U)
    q.bits.successor.poke(successor.B)
    d.clock.step(); q.valid.poke(false.B)
    d.io.response.valid.expect(true.B); d.io.response.bits.expect(expected.U)
  }

  it should "share published bases between PC, branch prediction and retiring successors" in {
    test(new AnsPcTargetMem()) { d =>
      init(d); publish(d, 0, 0x1000); publish(d, 1, 0x1010)
      val b = d.io.bju
      b.valid.poke(true.B); b.ftqOffset.poke(2.U)
      d.clock.step(); b.pc.expect(0x1004.U); b.predictedNext.expect(0x1008.U); b.predictedTaken.expect(false.B)
      b.ftqOffset.poke(6.U); d.clock.step(); b.predictedNext.expect(0x1010.U); b.valid.poke(false.B)
      query(d, 0, 2, false, 0x1004)
      query(d, 0, 6, true, 0x1010)
      query(d, 1, 6, true, 0x1020)
    }
  }
  it should "correct the newest target without waiting for publication and discard the younger suffix" in {
    test(new AnsPcTargetMem()) { d =>
      init(d); publish(d, 0, 0x1000); publish(d, 1, 0x1010); publish(d, 2, 0x1020)
      d.io.redirect.valid.poke(true.B); d.io.redirect.bits.isBranch.poke(true.B)
      ptr(d.io.redirect.bits.ftqPtr, 1); d.io.redirect.bits.ftqOffset.poke(2.U)
      d.io.redirect.bits.target.poke(0x2000.U); d.io.redirect.bits.taken.poke(true.B)
      d.io.publish.valid.poke(true.B); d.io.publish.ready.expect(false.B)
      d.io.restart.bits.value.expect(2.U); d.clock.step()
      d.io.publish.valid.poke(false.B); d.io.redirect.valid.poke(false.B)
      query(d, 0, 6, true, 0x1010)
      query(d, 1, 2, true, 0x2000)
      publish(d, 2, 0x2000)
      query(d, 2, 0, false, 0x2000)
    }
  }
  it should "let an older branch replace a younger correction in the same block" in {
    test(new AnsPcTargetMem()) { d =>
      init(d); publish(d, 0, 0x1000)
      for ((offset, target) <- Seq((4, 0x2000), (2, 0x3000))) {
        zero(d.io.redirect); d.io.redirect.valid.poke(true.B); d.io.redirect.bits.isBranch.poke(true.B)
        d.io.redirect.bits.ftqOffset.poke(offset.U); d.io.redirect.bits.taken.poke(true.B)
        d.io.redirect.bits.target.poke(target.U); d.clock.step(); d.io.redirect.valid.poke(false.B)
      }
      query(d, 0, 2, true, 0x3000)
    }
  }
  it should "preserve a full xRET target until its retirement query captures it" in {
    test(new AnsPcTargetMem()) { d =>
      init(d); publish(d, 0, 0x1000, end = 0)
      val target = BigInt("0001000000001000", 16)
      d.io.xretTarget.valid.poke(true.B); d.io.xretTarget.bits.target.poke(target.U)
      d.io.retire.valid.poke(true.B); d.io.retire.bits.successor.poke(true.B)
      d.io.xretTargetConsumed.valid.expect(true.B)
      d.clock.step(); d.io.xretTarget.valid.poke(false.B); d.io.retire.valid.poke(false.B)
      d.io.response.bits.expect(target.U)
    }
  }
  it should "preserve noncompact fetch faults and the predecessor successor without address aliasing" in {
    test(new AnsPcTargetMem()) { d =>
      init(d)
      val bad = BigInt("0001000000001000", 16)
      publish(d, 0, 0x1000, 0, Some(bad), taken = true)
      publish(d, 1, bad, 0, fault               = true)
      d.io.publish.ready.expect(false.B)
      query(d, 0, 0, true, bad); query(d, 1, 0, false, bad)
      zero(d.io.redirect); d.io.redirect.valid.poke(true.B); d.io.redirect.bits.target.poke(0x3000.U)
      d.clock.step(); d.io.redirect.valid.poke(false.B)
      publish(d, 2, 0x3000); query(d, 2, 0, false, 0x3000)
    }
  }
  it should "backpressure a full FTQ and capture a retiring response before wraparound reuse" in {
    test(new AnsPcTargetMem(BundleParams(ftqEntries = 4))) { d =>
      init(d)
      for (i <- 0 until 4) publish(d, i, 0x1000 + 4 * i, 0)
      d.io.publish.ready.expect(false.B)
      for (i <- 0 until 12) {
        query(d, i         % 8, 0, true, 0x1004 + 4 * i)
        publish(d, (i + 4) % 8, 0x1010 + 4 * i, 0)
      }
    }
  }
  it should "carry an RVC successor past the 48-bit physical limit without wrapping to zero" in {
    test(new AnsPcTargetMem()) { d =>
      init(d)
      val last = (BigInt(1) << 48) - 4
      val p    = d.io.publish.bits
      p.base.poke(last.U); p.endOffset.poke(1.U); p.endIsRvc.poke(true.B)
      p.predictedNextPc.poke((BigInt(1) << 48).U)
      d.io.publish.valid.poke(true.B); d.clock.step(); d.io.publish.valid.poke(false.B)
      d.io.retire.valid.poke(true.B); d.io.retire.bits.successor.poke(true.B)
      d.io.retire.bits.isRvc.poke(true.B)
      d.clock.step(); d.io.response.bits.expect((last + 2).U)
      d.io.retire.bits.ftqOffset.poke(1.U)
      d.clock.step(); d.io.retire.valid.poke(false.B)
      d.io.response.bits.expect((BigInt(1) << 48).U)
    }
  }

  it should "retain distinct Bare and signed virtual addresses in 48 storage bits" in {
    test(new AddressProbe) { d =>
      val valid  = Seq("0000800000001000", "ffff800000001000", "0000000000000000", "fffffffffffffffe")
      for (s <- valid) {
        val pc = BigInt(s, 16); d.io.in.poke(pc.U); d.io.fits.expect(true.B); d.io.expanded.expect(pc.U)
      }
      d.io.in.poke(BigInt("0000800000001000", 16).U)
      d.io.bareFault.expect(false.B); d.io.sv48Fault.expect(true.B)
      val bare   = d.io.compact.peek().litValue
      d.io.in.poke(BigInt("ffff800000001000", 16).U)
      d.io.bareFault.expect(true.B); d.io.sv48Fault.expect(false.B)
      d.io.compact.peek().litValue should not be bare
      for (s <- Seq("0001000000001000", "0000000000001001")) {
        d.io.in.poke(BigInt(s, 16).U); d.io.fits.expect(false.B)
      }
      val random = new scala.util.Random(48)
      for (_ <- 0 until 100) {
        val low = BigInt(48, random) & ~BigInt(1)
        val pc  = if (random.nextBoolean()) low else low | (BigInt(0xffff) << 48)
        d.io.in.poke(pc.U); d.io.expanded.expect(pc.U)
      }
    }
  }
}
