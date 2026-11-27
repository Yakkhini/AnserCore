package ansercore.mem

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scala.collection.mutable.ArrayBuffer
import ansercore.backend.Bundles._
import ansercore.backend.datapath.AnsScalarTimingHarness
import ansercore.backend.issue.{AnsIssueParams, IssueTestUtils}

class AnsMemTimingSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "scalar memory issue protocol"
  case class Event(kind: String, cycle: Int, port: Int, rob: Int, value: BigInt, source: Int = 0)

  it should "keep ownership across feedback and replay and deliver actual load operands through every timing window" in {
    test(new AnsScalarTimingHarness(memory = true)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      val events                                         = ArrayBuffer.empty[Event]
      var cycle                                          = 0
      def tick(n: Int = 1): Unit                         = for (_ <- 0 until n) {
        for ((ports, kind) <- Seq(d.io.data0 -> "data0", d.io.data1 -> "data1", d.io.execute -> "execute")) {
          for ((port, e) <- ports.zipWithIndex if port.valid.peek().litToBoolean) {
            val b = port.bits
            events += Event(
              kind,
              cycle,
              e,
              b.robIdx.peek().litValue.toInt,
              b.src(0).peek().litValue,
              b.dataSources(0).peek().litValue.toInt,
            )
          }
        }
        for ((w, e) <- d.io.wakeup.zipWithIndex if w.valid.peek().litToBoolean)
          events += Event("wake", cycle, e, w.bits.robIdx.peek().litValue.toInt, 0)
        for ((w, lane) <- d.io.memAttempt.zipWithIndex if w.valid.peek().litToBoolean)
          events += Event("attempt", cycle, lane, w.bits.robIdx.peek().litValue.toInt, w.bits.src(0).peek().litValue)
        for {
          (fs, port) <- d.io.memFeedback.zipWithIndex
          f          <- fs.responses if f.valid.peek().litToBoolean
        }
          events += Event("feedback", cycle, port, f.bits.robIdx.peek().litValue.toInt, f.bits.action.peek().litValue)
        for ((c, lane) <- d.io.memCancel.zipWithIndex if c.second.peek().litToBoolean)
          events += Event("cancel", cycle, lane, 0, 0)
        for ((w, port) <- d.io.intWb.zipWithIndex if w.wen.peek().litToBoolean)
          events += Event("intWb", cycle, port, w.addr.peek().litValue.toInt, w.data.peek().litValue)
        for ((w, port) <- d.io.fpWb.zipWithIndex if w.wen.peek().litToBoolean)
          events += Event("fpWb", cycle, port, w.addr.peek().litValue.toInt, w.data.peek().litValue)
        for ((w, port) <- d.io.robWb.zipWithIndex if w.valid.peek().litToBoolean)
          events += Event("rob", cycle, port, w.bits.peek().litValue.toInt, 0)
        d.clock.step(); cycle += 1
      }
      def reset(): Unit                                  = {
        Seq(
          d.io.flush,
          d.io.ldCancel,
          d.io.holdSelection,
          d.io.refuseUncertainData1,
          d.io.wakeDependency,
          d.io.data0Dependency,
          d.io.holdUncertainInput,
          d.io.holdUncertainResult,
          d.io.seedInt,
          d.io.seedFp,
          d.io.loadScript,
          d.io.storeRetry,
        ).foreach(IssueTestUtils.zero)
        Seq(d.io.loadAccept, d.io.replayAccept, d.io.replayEnable, d.io.storeAccept).foreach(_.foreach(_.poke(true.B)))
        d.io.enq.foreach(_.foreach { in => in.valid.poke(false.B); IssueTestUtils.zero(in.bits) })
        d.reset.poke(true.B); d.clock.step(2); d.reset.poke(false.B)
        d.io.seedInt.wen.poke(true.B); d.io.seedInt.addr.poke(5.U); d.io.seedInt.data.poke(7.U)
        d.io.seedFp.wen.poke(true.B); d.io.seedFp.addr.poke(5.U); d.io.seedFp.data.poke(9.U)
        d.clock.step()
        d.io.seedInt.addr.poke(10.U); d.io.seedInt.data.poke(999.U)
        d.io.seedFp.addr.poke(10.U); d.io.seedFp.data.poke(999.U)
        d.clock.step(); IssueTestUtils.zero(d.io.seedInt); IssueTestUtils.zero(d.io.seedFp)
        for (s <- d.io.loadScript) { s.data.poke(42.U); s.earlyWakeup.poke(true.B) }
        events.clear(); cycle = 0
      }
      def enq(
        iq:       Int,
        rob:      Int,
        dest:     Int,
        source:   Int     = 5,
        waiting:  Boolean = false,
        floating: Boolean = false,
        slot:     Int     = 0,
      ): Unit                                            = {
        val in = d.io.enq(iq)(slot)
        IssueTestUtils.zero(in.bits)
        in.valid.poke(true.B)
        val u  = in.bits
        u.robIdx.poke(rob.U); u.lqIdx.poke(rob.U); u.sqIdx.poke((rob + 1).U)
        u.pdest.poke(dest.U)
        u.fuType.poke(
          (if (iq == 5 || iq == 6) FuType.ldu
           else if (iq >= 7) FuType.stu
           else if (floating) FuType.falu
           else FuType.alu).U
        )
        u.intWen.poke((iq < 7 && !floating).B); u.fpWen.poke((iq < 7 && floating).B)
        u.srcType.foreach(_.poke(SrcType.none.U)); u.srcState.foreach(_.poke(SourceState.ready.U))
        u.srcType(0).poke((if (floating && iq != 5 && iq != 6) SrcType.floating else SrcType.integer).U)
        u.psrc(0).poke(source.U); u.srcState(0).poke((if (waiting) SourceState.waiting else SourceState.ready).U)
        if (iq < 5) {
          u.srcType(1).poke((if (floating) SrcType.floating else SrcType.integer).U); u.psrc(1).poke(5.U)
        }
        in.ready.expect(true.B)
      }
      def send(): Unit                                   = { tick(); d.io.enq.foreach(_.foreach(_.valid.poke(false.B))) }
      def until(cond: => Boolean, limit: Int = 80): Unit = {
        var n = 0
        while (!cond && n < limit) { tick(); n += 1 }
        assert(cond, s"timeout at $cycle: ${events.mkString(",")}")
      }
      def of(kind: String, rob: Int): Seq[Event]         = events.filter(e => e.kind == kind && e.rob == rob).toSeq

      for (offset <- 0 to 2) withClue(s"load hit window $offset: ") {
        reset(); d.io.holdSelection(0).poke(true.B)
        enq(5, 1, 10); enq(0, 2, 11, 10, waiting = true); send()
        until(d.io.wakeup(9).valid.peek().litToBoolean)
        tick(offset); d.io.holdSelection(0).poke(false.B); tick(18)
        of("execute", 2).map(_.value) shouldBe Seq(BigInt(42))
        of("data0", 2).head.source shouldBe Seq(DataSource.forward, DataSource.bypass, DataSource.registerFile)(offset)
        of("intWb", 11).map(_.value) shouldBe Seq(BigInt(49))
        of("feedback", 1).map(_.value) shouldBe Seq(AnsMemFeedbackAction.releaseIq.litValue)
        d.io.counts(5).expect(0.U)
      }

      // Request backpressure retains captured operands and IQ ownership without reissuing.
      reset(); d.io.loadAccept(0).poke(false.B)
      enq(5, 1, 10); send(); tick(12)
      of("attempt", 1) shouldBe empty
      d.io.counts(5).expect(1.U)
      d.io.loadAccept(0).poke(true.B); tick(16)
      of("attempt", 1).map(_.value) shouldBe Seq(BigInt(7))
      of("intWb", 10).map(_.value) shouldBe Seq(BigInt(42))

      // Historical enqueue wakeup and an existing entry see the same producer identity.
      reset(); enq(5, 1, 10); send()
      until(d.io.wakeup(9).valid.peek().litToBoolean)
      enq(0, 2, 11, 10, waiting = true); send(); tick(18)
      of("intWb", 11).map(_.value) shouldBe Seq(BigInt(49))

      for {
        scenario <- Seq(LoadScenario.queueReplay, LoadScenario.fastReplay)
        offset   <- 0 to 2
      }
        withClue(s"replay $scenario cancellation window $offset: ") {
          reset(); d.io.holdSelection(0).poke(true.B)
          d.io.loadScript(0).scenario.poke(scenario.U); d.io.loadScript(0).failures.poke(2.U)
          enq(5, 1, 10); enq(0, 2, 11, 10, waiting = true); enq(1, 3, 12, 11, waiting = true); send()
          until(d.io.wakeup(9).valid.peek().litToBoolean)
          tick(offset); d.io.holdSelection(0).poke(false.B); tick(42)
          of("attempt", 1).size shouldBe 3
          of("execute", 1).size shouldBe 1
          of("feedback", 1).size shouldBe 1
          events.count(_.kind == "cancel") shouldBe 2
          of("intWb", 11).map(_.value) shouldBe Seq(BigInt(49))
          of("intWb", 12).map(_.value) shouldBe Seq(BigInt(56))
          of("rob", 1).size shouldBe 1
        }

      for (scenario <- Seq(LoadScenario.retryIq, LoadScenario.earlyRetry, LoadScenario.queueReplay)) {
        reset(); d.io.replayAccept(0).poke(false.B)
        d.io.loadScript(0).scenario.poke(scenario.U); d.io.loadScript(0).failures.poke(1.U)
        enq(5, 1, 10); enq(0, 2, 11, 10, waiting = true); send()
        until(of("feedback", 1).nonEmpty)
        d.io.loadScript(0).scenario.poke(LoadScenario.hit.U); d.io.loadScript(0).failures.poke(0.U)
        tick(28)
        of("execute", 1).size shouldBe 2
        of("feedback", 1).map(_.value) shouldBe Seq(
          AnsMemFeedbackAction.retryIq.litValue,
          AnsMemFeedbackAction.releaseIq.litValue,
        )
        of("intWb", 11).map(_.value) shouldBe Seq(BigInt(49))
      }

      // Two load lanes, load-to-load and load-to-store-data dependencies.
      reset(); d.io.loadScript(1).data.poke(60.U)
      enq(5, 1, 10); enq(6, 2, 11, 10, waiting = true); enq(8, 3, 0, 10, waiting = true); send(); tick(32)
      of("attempt", 2).head.value shouldBe 42
      of("execute", 3).head.value shouldBe 42
      of("intWb", 11).map(_.value) shouldBe Seq(BigInt(60))

      // Different lanes can succeed and cancel on the same cycle.
      reset(); d.io.loadScript(0).scenario.poke(LoadScenario.queueReplay.U)
      d.io.loadScript(0).failures.poke(1.U); d.io.loadScript(1).data.poke(60.U)
      enq(5, 1, 10); enq(6, 2, 12); enq(0, 3, 11, 10, waiting = true)
      enq(1, 4, 13, 12, waiting                               = true); send(); tick(32)
      events.filter(_.kind == "cancel").map(_.port).toSeq shouldBe Seq(0)
      of("intWb", 11).map(_.value) shouldBe Seq(BigInt(49))
      of("intWb", 13).map(_.value) shouldBe Seq(BigInt(67))

      reset(); enq(5, 1, 10, floating = true); enq(3, 2, 11, 10, waiting = true, floating = true); send(); tick(26)
      of("wake", 1) shouldBe empty
      of("fpWb", 11).map(_.value) shouldBe Seq(BigInt(51))

      // A rejected address is reissued without reissuing the already accepted data half.
      reset(); d.io.storeRetry.poke(true.B)
      enq(7, 1, 0); enq(8, 1, 0); send()
      until(of("feedback", 1).nonEmpty); d.io.storeRetry.poke(false.B); tick(25)
      of("execute", 1).count(_.port == 11) shouldBe 2
      of("execute", 1).count(_.port == 12) shouldBe 1
      of("rob", 1).map(_.port).sorted shouldBe Seq(
        AnsIssueParams.lsuEventCompletionBase,
        AnsIssueParams.lsuEventCompletionBase + 1,
      )

      // Flush destroys a retained replay, including its future wakeup/feedback/WB.
      reset(); d.io.loadScript(0).scenario.poke(LoadScenario.queueReplay.U)
      d.io.loadScript(0).failures.poke(1.U); d.io.replayEnable(0).poke(false.B)
      enq(5, 1, 10); send(); until(d.io.replaying(0).peek().litToBoolean)
      d.io.flush.valid.poke(true.B); d.io.flush.bits.robIdx.poke(1.U); d.io.flush.bits.flushItself.poke(true.B)
      tick(); IssueTestUtils.zero(d.io.flush); d.io.replayEnable(0).poke(true.B); tick(16)
      of("attempt", 1).size shouldBe 1
      of("intWb", 10) shouldBe empty
      of("rob", 1) shouldBe empty

      for (delay <- 0 to 2) {
        reset(); enq(5, 1, 10); enq(0, 2, 11, 10, waiting = true); send()
        until(d.io.memAttempt(0).valid.peek().litToBoolean); tick(delay)
        d.io.flush.valid.poke(true.B); d.io.flush.bits.robIdx.poke(1.U); d.io.flush.bits.flushItself.poke(true.B)
        tick(); IssueTestUtils.zero(d.io.flush); tick(16)
        of("intWb", 10) shouldBe empty
        of("intWb", 11) shouldBe empty
        of("rob", 1) shouldBe empty
        d.io.counts(5).expect(0.U)
      }
    }
  }
}
