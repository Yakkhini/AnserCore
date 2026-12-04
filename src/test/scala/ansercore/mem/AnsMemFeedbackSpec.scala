package ansercore.mem

import chisel3._
import chisel3.util._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.Bundles._
import ansercore.backend.issue._
import ansercore.backend.rename.AnsRenameRedirect
import IssueTestUtils.zero

class AnsMemFeedbackHarness extends Module {
  val p      = BundleParams()
  val config = AnsIssueParams.memScheduler.iqs.head.copy(numEntries = 4)
  val io     = IO(new Bundle {
    val enq      = Vec(2, Flipped(Decoupled(new AnsScheduleRequest(p))))
    val feedback = Input(new AnsMemFeedbackPorts(p))
    val flush    = Input(Valid(new AnsRenameRedirect(p)))
    val hold     = Input(Bool())
    val issued   = Output(Valid(new ExuInput(p, ExecutionUnitParams(numRegSrc = p.numSrc))))
    val count    = Output(UInt(AnsIssueParams.iqValidNumWidth.W))
  })
  val q      = Module(new AnsIssueQueue(p, config))
  q.io.enq                    <> io.enq
  q.io.flush                  := io.flush
  q.io.memFeedback.get(0)     := io.feedback
  q.io.wakeUpFromIQ           := 0.U.asTypeOf(q.io.wakeUpFromIQ)
  q.io.wakeUpFromWB           := 0.U.asTypeOf(q.io.wakeUpFromWB)
  q.io.ldCancel               := 0.U.asTypeOf(q.io.ldCancel)
  q.io.data0Cancel            := 0.U.asTypeOf(q.io.data0Cancel)
  q.io.wbBusyTableRead        := 0.U.asTypeOf(q.io.wbBusyTableRead)
  q.io.exuBusy(0)             := Mux(io.hold, Fill(FuType.width, 1.U), 0.U)
  q.io.deq(0).ready           := true.B
  q.io.data0Resp              := 0.U.asTypeOf(q.io.data0Resp)
  q.io.data1Resp              := 0.U.asTypeOf(q.io.data1Resp)
  q.io.data1Resp(0).valid     := RegNext(q.io.deq(0).fire, false.B)
  q.io.data1Resp(0).bits.resp := IssueRespType.uncertain.U
  io.issued.valid             := q.io.deq(0).valid
  io.issued.bits              := q.io.deq(0).bits.common
  io.count                    := q.io.status.validCnt
}

class AnsMemFeedbackSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "Mem-IQ feedback"
  it should "reject two terminal feedbacks for the same attempt" in {
    assertThrows[ChiselAssertionError] {
      test(new AnsMemFeedbackHarness) { d =>
        zero(d.io.flush); zero(d.io.feedback); d.io.hold.poke(false.B)
        d.io.enq.foreach { p => p.valid.poke(false.B); zero(p.bits) }
        d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
        d.io.enq(0).valid.poke(true.B)
        d.io.enq(0).bits.fuType.poke(FuType.ldu.U)
        d.io.enq(0).bits.srcType.foreach(_.poke(SrcType.none.U))
        d.clock.step(); d.io.enq(0).valid.poke(false.B); d.clock.step(10)
        d.io.feedback.responses.foreach(_.valid.poke(true.B))
        d.clock.step()
      }
    }
  }
  it should "match identities after migration, retain entries beyond the timer, and process both feedback ports" in {
    test(new AnsMemFeedbackHarness) { d =>
      zero(d.io.flush); zero(d.io.feedback); d.io.hold.poke(true.B)
      d.io.enq.foreach { p => p.valid.poke(false.B); zero(p.bits) }
      d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
      def enq(slot: Int, rob: Int): Unit                                            = {
        val p = d.io.enq(slot)
        p.valid.poke(true.B); zero(p.bits)
        p.bits.robIdx.poke(rob.U); p.bits.lqIdx.poke(rob.U); p.bits.sqIdx.poke((rob + 1).U)
        p.bits.fuType.poke(FuType.ldu.U); p.bits.srcType.foreach(_.poke(SrcType.none.U))
        p.ready.expect(true.B)
      }
      def feedback(p: Valid[AnsMemIssueFeedback], rob: Int, release: Boolean): Unit = {
        p.valid.poke(true.B); p.bits.robIdx.poke(rob.U)
        p.bits.lqIdx.poke(rob.U); p.bits.sqIdx.poke((rob + 1).U)
        p.bits.action.poke(if (release) AnsMemFeedbackAction.releaseIq else AnsMemFeedbackAction.retryIq)
      }
      enq(0, 1); enq(1, 2); d.clock.step(); d.io.enq.foreach(_.valid.poke(false.B))
      d.clock.step(4); d.io.count.expect(2.U); d.io.hold.poke(false.B)
      var issued                                                                    = Vector.empty[Int]
      for (_ <- 0 until 12) {
        if (d.io.issued.valid.peek().litToBoolean) issued :+= d.io.issued.bits.robIdx.peek().litValue.toInt
        d.clock.step()
      }
      issued.sorted shouldBe Vector(1, 2); d.io.count.expect(2.U)
      feedback(d.io.feedback.early, 1, release = true)
      // Same rob but wrong SQ identity must not release the second entry.
      feedback(d.io.feedback.late, 2, release  = true); d.io.feedback.late.bits.sqIdx.poke(31.U)
      d.clock.step(); zero(d.io.feedback); d.io.count.expect(1.U)
      feedback(d.io.feedback.late, 2, release  = false); d.clock.step(); zero(d.io.feedback)
      var retries                                                                   = 0
      for (_ <- 0 until 10) {
        if (d.io.issued.valid.peek().litToBoolean) {
          d.io.issued.bits.robIdx.expect(2.U); d.io.issued.bits.isFirstIssue.expect(false.B); retries += 1
        }
        d.clock.step()
      }
      retries shouldBe 1
      feedback(d.io.feedback.late, 2, release  = true); d.clock.step(); zero(d.io.feedback); d.io.count.expect(0.U)

      enq(0, 3); enq(1, 4); d.clock.step(); d.io.enq.foreach(_.valid.poke(false.B)); d.clock.step(12)
      feedback(d.io.feedback.early, 3, release = true); feedback(d.io.feedback.late, 4, release = true)
      d.clock.step(); zero(d.io.feedback); d.io.count.expect(0.U)

      enq(0, 5); d.clock.step(); d.io.enq(0).valid.poke(false.B); d.clock.step(8)
      d.io.flush.valid.poke(true.B); d.io.flush.bits.robIdx.poke(5.U); d.io.flush.bits.flushItself.poke(true.B)
      feedback(d.io.feedback.late, 5, release = true); d.clock.step(); zero(d.io.flush); zero(d.io.feedback)
      d.io.count.expect(0.U)
      enq(0, 6); d.clock.step(); d.io.enq(0).valid.poke(false.B); d.clock.step(8)
      feedback(d.io.feedback.late, 5, release = true); d.clock.step(); zero(d.io.feedback)
      d.io.count.expect(1.U)
    }
  }
}
