package ansercore.backend.datapath

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.Bundles._
import ansercore.backend.issue.{AnsIssueParams, IssueTestUtils}
import IssueTestUtils.zero

class AnsWbDataPathSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "AnsWbDataPath"
  it should "write fixed and uncertain results together and preserve completion metadata without requiring PRF writes" in {
    test(new AnsWbDataPath()) { d =>
      d.io.branchAccepted.poke(true.B)
      zero(d.io.flush); zero(d.io.fromExu); zero(d.io.fromLsu); zero(d.io.fromLsuCompletion)
      d.io.fromUncertain.valid.poke(false.B); zero(d.io.fromUncertain.bits)
      val fixed = d.io.fromExu(1)
      fixed.valid.poke(true.B);
      fixed.bits.intWen.poke(true.B); fixed.bits.pdest.poke(10.U)
      fixed.bits.robIdx.poke(3.U); fixed.bits.data(0).poke(99.U)
      val u     = d.io.fromUncertain
      u.valid.poke(true.B); u.bits.intWen.poke(true.B)
      u.bits.pdest.poke(11.U); u.bits.robIdx.poke(4.U); u.bits.data(0).poke(123.U)
      u.bits.exceptionBits.poke(8.U); u.bits.commitSelfFlush.poke(true.B)
      u.ready.expect(true.B)
      d.io.toIntRf(1).wen.expect(true.B); d.io.toIntRf(1).data.expect(99.U)
      d.io.toIntRf(3).wen.expect(false.B)
      d.io.toRob(1).valid.expect(true.B); d.io.toRob(1).bits.robIdx.expect(3.U)
      val rob   = d.io.toRob(AnsIssueParams.uncertainCompletionIdx)
      rob.valid.expect(true.B); rob.bits.robIdx.expect(4.U)
      rob.bits.exceptionBits.expect(8.U); rob.bits.flushPipe.expect(true.B); rob.bits.exceptionBits.expect(8.U)
      for (fu <- Seq(FuType.fence, FuType.csr, FuType.div)) {
        u.bits.intWen.poke(false.B)
        d.io.toIntRf(3).wen.expect(false.B)
        rob.valid.expect(true.B); d.io.toRob(1).valid.expect(true.B)
      }
      d.io.flush.valid.poke(true.B); d.io.flush.bits.robIdx.poke(4.U); d.io.flush.bits.flushItself.poke(true.B)
      rob.valid.expect(false.B); d.io.toRob(1).valid.expect(true.B)
      d.io.toIntRf(4).wen.expect(false.B); d.io.toIntRf(5).wen.expect(false.B)
    }
  }
  it should "assert if two fixed results collide at writeback" in {
    assertThrows[chiseltest.ChiselAssertionError] {
      test(new AnsWbDataPath()) { d =>
        d.io.branchAccepted.poke(true.B)
        zero(d.io.flush); zero(d.io.fromExu); zero(d.io.fromLsu); zero(d.io.fromLsuCompletion)
        d.io.fromUncertain.valid.poke(false.B); zero(d.io.fromUncertain.bits)
        for ((e, fu) <- Seq(1 -> FuType.mul, 2 -> FuType.alu)) {
          d.io.fromExu(e).valid.poke(true.B);
          d.io.fromExu(e).bits.intWen.poke(true.B)
        }
        d.clock.step()
      }
    }
  }

  it should "omit FP write capability from the integer control result" in {
    test(new AnsWbDataPath()) { d =>
      d.io.branchAccepted.poke(true.B)
      assert(d.io.fromUncertain.bits.fpField.isEmpty)
    }
  }

  it should "separate LSU final results and store events from memory EXU placeholders and branch redirects" in {
    test(new AnsWbDataPath()) { d =>
      d.io.branchAccepted.poke(true.B)
      zero(d.io.flush); zero(d.io.fromExu); zero(d.io.fromLsu); zero(d.io.fromLsuCompletion)
      d.io.fromUncertain.valid.poke(false.B); zero(d.io.fromUncertain.bits)
      val memory = AnsIssueParams.allExus.filter(e => e.isLoad || e.isStore)
      for (e <- memory) {
        d.io.fromExu(e.exuIdx).valid.poke(true.B)
        d.io.fromExu(e.exuIdx).bits.intWen.poke(true.B)
        d.io.toRob.take(9).foreach(_.valid.expect(false.B))
      }
      d.io.toIntRf(4).wen.expect(false.B)
      val load   = d.io.fromLsu(0)
      load.valid.poke(true.B); load.bits.robIdx.poke(9.U); load.bits.robUopIdx.poke(2.U)
      load.bits.intWen.poke(true.B); load.bits.pdest.poke(17.U); load.bits.data.poke(123.U)
      d.io.toIntRf(4).wen.expect(true.B); d.io.toIntRf(4).data.expect(123.U)
      val result = d.io.toRob(AnsIssueParams.lsuResultCompletionBase)
      result.valid.expect(true.B); result.bits.robUopIdx.expect(2.U)
      load.bits.exceptionBits.poke((1 << ExceptionBits.loadAccessFault).U)
      d.io.toIntRf(4).wen.expect(false.B); result.valid.expect(true.B)
      val store  = d.io.fromLsuCompletion(0)
      store.valid.poke(true.B); store.bits.robIdx.poke(8.U); store.bits.completionIdx.poke(1.U)
      d.io.toRob(AnsIssueParams.lsuEventCompletionBase).bits.completionIdx.expect(1.U)
      val branch = d.io.fromExu(5)
      branch.valid.poke(true.B); branch.bits.robIdx.poke(7.U)
      branch.bits.branchRedirect.get.poke(true.B); branch.bits.branchTarget.get.poke(0x4000.U)
      d.io.redirect.valid.expect(true.B); d.io.redirect.bits.target.expect(0x4000.U)
      d.io.branchAccepted.poke(false.B)
      d.io.redirect.valid.expect(true.B); d.io.toRob(5).valid.expect(false.B)
      d.io.branchAccepted.poke(true.B); d.io.toRob(5).valid.expect(true.B)
      assert(d.io.toRob(0).bits.flushField.isEmpty)
      d.io.flush.valid.poke(true.B); d.io.flush.bits.robIdx.poke(8.U)
      d.io.flush.bits.flushItself.poke(true.B)
      result.valid.expect(false.B)
      d.io.toRob(AnsIssueParams.lsuEventCompletionBase).valid.expect(false.B)
      d.io.redirect.valid.expect(true.B)
    }
  }

  it should "route all load lanes and independent store completions while suppressing failed register writes" in {
    test(new AnsWbDataPath()) { d =>
      d.io.branchAccepted.poke(true.B)
      zero(d.io.flush)
      zero(d.io.fromExu)
      zero(d.io.fromLsu)
      zero(d.io.fromLsuCompletion)
      d.io.fromUncertain.valid.poke(false.B)
      zero(d.io.fromUncertain.bits)

      for ((event, lane) <- d.io.fromLsuCompletion.zipWithIndex) {
        event.valid.poke(true.B)
        event.bits.robIdx.poke((4 + lane).U)
        event.bits.robUopIdx.poke(lane.U)
        event.bits.completionIdx.poke(lane.U)
      }

      for (writeFp <- Seq(false, true)) {
        for ((result, lane) <- d.io.fromLsu.zipWithIndex) {
          result.valid.poke(true.B)
          result.bits.robIdx.poke((10 + lane).U)
          result.bits.robUopIdx.poke(lane.U)
          result.bits.pdest.poke((20 + lane).U)
          result.bits.data.poke((100 + lane).U)
          result.bits.intWen.poke((!writeFp).B)
          result.bits.fpWen.poke(writeFp.B)
        }
        for (lane <- d.io.fromLsu.indices) {
          val intPort    = d.io.toIntRf(AnsIssueParams.lsuIntWbBase + lane)
          val fpPort     = d.io.toFpRf(AnsIssueParams.lsuFpWbBase + lane)
          intPort.wen.expect((!writeFp).B)
          fpPort.wen.expect(writeFp.B)
          for (port <- Seq(intPort, fpPort)) {
            port.addr.expect((20 + lane).U)
            port.data.expect((100 + lane).U)
          }
          val completion = d.io.toRob(AnsIssueParams.lsuResultCompletionBase + lane)
          completion.valid.expect(true.B)
          completion.bits.robIdx.expect((10 + lane).U)
          completion.bits.robUopIdx.expect(lane.U)
        }
        d.clock.step()
      }

      // Failed results notify ROB without writing PRF/RegCache; other lanes can write back independently.
      for (lane <- d.io.fromLsu.indices) {
        for (replay <- Seq(false, true)) {
          val result     = d.io.fromLsu(lane)
          result.bits.intWen.poke(true.B)
          result.bits.fpWen.poke(false.B)
          result.bits.exceptionBits.poke((if (replay) 0 else 1 << ExceptionBits.loadAccessFault).U)
          result.bits.replayInst.poke(replay.B)
          val completion = d.io.toRob(AnsIssueParams.lsuResultCompletionBase + lane)
          completion.valid.expect(true.B)
          completion.bits.exceptionBits.expect((if (replay) 0 else 1 << ExceptionBits.loadAccessFault).U)
          completion.bits.replayInst.expect(replay.B)
          d.io.toIntRf(AnsIssueParams.lsuIntWbBase + lane).wen.expect(false.B)
          d.io.toFpRf(AnsIssueParams.lsuFpWbBase + lane).wen.expect(false.B)
          d.clock.step()
        }
        d.io.fromLsu(lane).bits.exceptionBits.poke(0.U)
        d.io.fromLsu(lane).bits.replayInst.poke(false.B)
      }

      // Cancel the load result while preserving an older store completion.
      d.io.flush.valid.poke(true.B)
      d.io.flush.bits.robIdx.poke(10.U)
      d.io.flush.bits.flushItself.poke(true.B)
      for (lane <- d.io.fromLsu.indices) {
        d.io.toRob(AnsIssueParams.lsuResultCompletionBase + lane).valid.expect(false.B)
        d.io.toIntRf(AnsIssueParams.lsuIntWbBase + lane).wen.expect(false.B)
        d.io.toFpRf(AnsIssueParams.lsuFpWbBase + lane).wen.expect(false.B)
      }
      for (lane <- d.io.fromLsuCompletion.indices) {
        val completion = d.io.toRob(AnsIssueParams.lsuEventCompletionBase + lane)
        completion.valid.expect(true.B)
        completion.bits.robIdx.expect((4 + lane).U)
        completion.bits.robUopIdx.expect(lane.U)
        completion.bits.completionIdx.expect(lane.U)
      }
      d.clock.step()
    }
  }

}
