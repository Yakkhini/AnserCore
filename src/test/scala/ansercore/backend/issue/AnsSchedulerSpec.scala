package ansercore.backend.issue

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import ansercore.backend.Bundles._
import ansercore.mem.AnsMemFeedbackAction

/** MemScheduler Dispatch-to-IQ and LSU interface tests. Cover registered load wakeups with input/output redirect
  * filtering, EXU-routed early/late feedback, address-only STA readiness, STD data copied from Dispatch slot1 to slot0,
  * and Dispatch ready as the AND of STA/STD readiness. Use Verilator because interpreted simulation of Scheduler is
  * expensive.
  */
class AnsSchedulerSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private val params = BundleParams(renameWidth = 4)
  private val schd   = AnsIssueParams.memScheduler

  private val staEnq = schd.dispatchPortOf("STA0", 0)
  private val staDeq = schd.iqs.takeWhile(_.name != "STA0").map(_.numDeq).sum
  private val stdDeq = schd.iqs.takeWhile(_.name != "STD0").map(_.numDeq).sum

  private val addrPreg = 8
  private val dataPreg = 12

  private def clearDynInst(uop: AnsScheduleRequest): Unit = {
    uop.instr.poke(0.U)
    uop.ftqPtr.value.poke(0.U)
    uop.ftqPtr.flag.poke(false.B)
    uop.ftqOffset.poke(0.U)
    uop.fuType.poke(0.U)
    uop.fuOpType.poke(0.U)
    uop.intWen.poke(false.B)
    uop.fpWen.poke(false.B)
    uop.commitSelfFlush.poke(false.B)
    uop.immType.poke(0.U)
    uop.imm.poke(0.U)
    uop.pdest.poke(0.U)
    uop.robIdx.poke(0.U)
    uop.lqIdx.poke(0.U)
    uop.sqIdx.poke(0.U)
    for (j <- 0 until params.numSrc) {
      uop.psrc(j).poke(0.U)
      uop.srcType(j).poke(SrcType.none.U)
      uop.srcState(j).poke(SourceState.ready.U)
      uop.srcLoadDependency(j).foreach(_.poke(0.U))
      uop.useRegCache.foreach(_(j).poke(false.B))
      uop.regCacheIdx.foreach(_(j).poke(0.U))
    }
  }

  private def idle(dut: AnsSchedulerMem): Unit = {
    IssueTestUtils.zero(dut.io.memFeedback)
    IssueTestUtils.zero(dut.io.loadWakeup)
    dut.io.flush.valid.poke(false.B)
    dut.io.flush.bits.robIdx.poke(0.U)
    dut.io.flush.bits.flushItself.poke(false.B)

    for (p <- 0 until schd.dispatchEnqPorts) {
      dut.io.fromDispatch(p).valid.poke(false.B)
      clearDynInst(dut.io.fromDispatch(p).bits)
    }
    for (p <- 0 until AnsIssueParams.nIntWb + AnsIssueParams.nFpWb) {
      dut.io.writeBackWakeup(p).valid.poke(false.B)
      dut.io.writeBackWakeup(p).bits.intWen.poke(false.B)
      dut.io.writeBackWakeup(p).bits.fpWen.poke(false.B)
      dut.io.writeBackWakeup(p).bits.pdest.poke(0.U)
    }
    for (p <- 0 until AnsIssueParams.nExu) {
      dut.io.exuBusy(p).poke(0.U)
      dut.io.wakeupIn(p).valid.poke(false.B)
      dut.io.wakeupIn(p).bits.robIdx.poke(0.U)
      dut.io.wakeupIn(p).bits.intWen.poke(false.B)
      dut.io.wakeupIn(p).bits.fpWen.poke(false.B)
      dut.io.wakeupIn(p).bits.pdest.poke(0.U)
      dut.io.wakeupIn(p).bits.loadDependency.foreach(_.poke(0.U))
      dut.io.wakeupIn(p).bits.is0Lat.poke(false.B)
      dut.io.wakeupIn(p).bits.rcDest.foreach(_.poke(0.U))

      dut.io.fromDataPath.data0Resp(p).valid.poke(false.B)
      dut.io.fromDataPath.data0Resp(p).bits.fuType.poke(0.U)
      dut.io.fromDataPath.data0Resp(p).bits.resp.poke(IssueRespType.block.U)
      dut.io.fromDataPath.data1Resp(p).valid.poke(false.B)
      dut.io.fromDataPath.data1Resp(p).bits.fuType.poke(0.U)
      dut.io.fromDataPath.data1Resp(p).bits.resp.poke(IssueRespType.block.U)
      dut.io.fromDataPath.data0Cancel(p).poke(false.B)
      dut.io.fromDataPath.rcDest.foreach(_(p).poke(0.U))
      dut.io.wbBusyTableRead(p).intWbBusyTable.poke(0.U)
      dut.io.wbBusyTableRead(p).fpWbBusyTable.poke(0.U)
    }
    for (l <- 0 until params.loadPipelineWidth) {
      dut.io.ldCancel(l).first.poke(false.B)
      dut.io.ldCancel(l).second.poke(false.B)
    }
    for (p <- 0 until schd.numDeqPorts) {
      dut.io.deq(p).ready.poke(true.B)
    }
  }

  /** Store instruction: slot0 is address rs1 and slot1 is store data rs2. */
  private def storeUop(uop: AnsScheduleRequest, addrReady: Boolean, dataReady: Boolean): Unit = {
    clearDynInst(uop)
    uop.fuType.poke(FuType.stu.U)
    uop.psrc(0).poke(addrPreg.U)
    uop.srcType(0).poke(SrcType.integer.U)
    uop.srcState(0).poke((if (addrReady) SourceState.ready else SourceState.waiting).U)
    uop.psrc(1).poke(dataPreg.U)
    uop.srcType(1).poke(SrcType.integer.U)
    uop.srcState(1).poke((if (dataReady) SourceState.ready else SourceState.waiting).U)
  }

  private def enqueueStore(
    dut:       AnsSchedulerMem,
    port:      Int,
    addrReady: Boolean,
    dataReady: Boolean,
  ): Unit = {
    dut.io.fromDispatch(port).valid.poke(true.B)
    storeUop(dut.io.fromDispatch(port).bits, addrReady, dataReady)
    dut.clock.step()
    dut.io.fromDispatch(port).valid.poke(false.B)
  }

  /** Model DataPath: data0 is silent on success; report data1 success for the preceding cycle's dequeue. */
  private def answerDeq(dut: AnsSchedulerMem, pending: Array[Boolean]): Unit = {
    val ports = Seq(staDeq -> "STA0", stdDeq -> "STD0")
    ports.zipWithIndex.foreach { case ((_, exuName), idx) =>
      val resp = dut.io.fromDataPath.data1Resp(AnsIssueParams.exuIdxOf(exuName))
      resp.valid.poke(pending(idx).B)
      resp.bits.fuType.poke(0.U)
      resp.bits.resp.poke(IssueRespType.success.U)
    }
    ports.zipWithIndex.foreach { case ((port, _), idx) =>
      pending(idx) = dut.io.deq(port).valid.peek().litToBoolean
    }
  }

  /** Wait up to cycles cycles for a dequeue port to issue, returning (psrc(0), srcType(0)). */
  private def firstIssue(
    dut:    AnsSchedulerMem,
    port:   Int,
    cycles: Int = 10,
  ): Option[(Int, Int)] = {
    var result: Option[(Int, Int)] = None
    var i                          = 0
    while (i < cycles && result.isEmpty) {
      dut.clock.step()
      if (dut.io.deq(port).valid.peek().litToBoolean) {
        result = Some(
          (dut.io.deq(port).bits.psrc(0).peek().litValue.toInt, dut.io.deq(port).bits.srcType(0).peek().litValue.toInt)
        )
      }
      i += 1
    }
    result
  }

  behavior of "AnsScheduler"

  it should "broadcast each LSU load wakeup after one cycle and filter redirects at input and output" in {
    test(new AnsSchedulerMem(params, schd)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      idle(dut)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      for ((exu, lane) <- AnsIssueParams.loadExus.zipWithIndex) {
        val wake = dut.io.loadWakeup(lane)
        wake.valid.poke(true.B)
        wake.bits.robIdx.poke((10 + lane).U)
        wake.bits.robUopIdx.poke(lane.U)
        wake.bits.pdest.poke((20 + lane).U)
        dut.io.wakeupOut(exu.exuIdx).valid.expect(false.B)
      }
      dut.clock.step()
      IssueTestUtils.zero(dut.io.loadWakeup)
      for ((exu, lane) <- AnsIssueParams.loadExus.zipWithIndex) {
        val wake = dut.io.wakeupOut(exu.exuIdx)
        wake.valid.expect(true.B)
        wake.bits.robIdx.expect((10 + lane).U)
        wake.bits.pdest.expect((20 + lane).U)
        wake.bits.intWen.expect(true.B)
        wake.bits.fpWen.expect(false.B)
      }
      for (exu <- AnsIssueParams.allExus if !exu.isLoad) dut.io.wakeupOut(exu.exuIdx).valid.expect(false.B)

      // Output-cycle redirects cancel only younger lanes and must preserve older valid wakeups.
      dut.io.flush.valid.poke(true.B)
      dut.io.flush.bits.robIdx.poke(11.U)
      dut.io.flush.bits.flushItself.poke(true.B)
      for ((exu, lane) <- AnsIssueParams.loadExus.zipWithIndex) {
        dut.io.wakeupOut(exu.exuIdx).valid.expect((lane == 0).B)
      }
      dut.clock.step()
      IssueTestUtils.zero(dut.io.flush)
      for (exu <- AnsIssueParams.loadExus) dut.io.wakeupOut(exu.exuIdx).valid.expect(false.B)

      // A notification canceled at input must not reappear next cycle or after redirect deasserts.
      for ((_, lane) <- AnsIssueParams.loadExus.zipWithIndex) {
        dut.io.loadWakeup(lane).valid.poke(true.B)
        dut.io.loadWakeup(lane).bits.robIdx.poke((10 + lane).U)
      }
      dut.io.flush.valid.poke(true.B)
      dut.io.flush.bits.robIdx.poke(10.U)
      dut.io.flush.bits.flushItself.poke(true.B)
      dut.clock.step()
      IssueTestUtils.zero(dut.io.loadWakeup)
      IssueTestUtils.zero(dut.io.flush)
      for (_ <- 0 until 2) {
        for (exu <- AnsIssueParams.loadExus) dut.io.wakeupOut(exu.exuIdx).valid.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "route LSU feedback to its own IQ and retry only the requested load attempt" in {
    test(new AnsSchedulerMem(params, schd)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      idle(dut)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      val loads   = AnsIssueParams.loadExus
      val issued  = Array.fill(loads.size)(0)
      val pending = Array.fill(loads.size)(false)

      def tick(): Unit = {
        for ((exu, lane) <- loads.zipWithIndex) {
          val response = dut.io.fromDataPath.data1Resp(exu.exuIdx)
          response.valid.poke(pending(lane).B)
          response.bits.resp.poke(IssueRespType.uncertain.U)
          val out      = dut.io.deq(schd.deqExuIdx.indexOf(exu.exuIdx))
          pending(lane) = out.valid.peek().litToBoolean
          if (pending(lane)) {
            out.bits.common.robIdx.expect((20 + lane).U)
            issued(lane) += 1
          }
        }
        dut.clock.step()
      }

      def feedback(portLane: Int, instructionLane: Int, release: Boolean, late: Boolean): Unit = {
        val index    = AnsIssueParams.memFeedbackExus.indexWhere(_.exuIdx == loads(portLane).exuIdx)
        val ports    = dut.io.memFeedback(index)
        val response = if (late) ports.late else ports.early
        response.valid.poke(true.B)
        response.bits.robIdx.poke((20 + instructionLane).U)
        response.bits.robUopIdx.poke(instructionLane.U)
        response.bits.lqIdx.poke((4 + instructionLane).U)
        response.bits.sqIdx.poke((6 + instructionLane).U)
        response.bits.action.poke(if (release) AnsMemFeedbackAction.releaseIq else AnsMemFeedbackAction.retryIq)
      }

      for ((exu, lane) <- loads.zipWithIndex) {
        val input = dut.io.fromDispatch(schd.dispatchPortOf(exu.name, 0))
        input.valid.poke(true.B)
        input.bits.fuType.poke(FuType.ldu.U)
        input.bits.robIdx.poke((20 + lane).U)
        input.bits.robUopIdx.poke(lane.U)
        input.bits.lqIdx.poke((4 + lane).U)
        input.bits.sqIdx.poke((6 + lane).U)
        input.ready.expect(true.B)
      }
      tick()
      dut.io.fromDispatch.foreach(_.valid.poke(false.B))
      for (_ <- 0 until 8) tick()
      issued.toSeq shouldBe Seq.fill(loads.size)(1)
      for (exu <- loads) dut.io.IQValidNumVec(exu.exuIdx).expect(1.U)

      // Feedback on the wrong lane cannot release another IQ's entry even with matching identity.
      feedback(portLane = 1, instructionLane = 0, release = true, late = false)
      tick()
      IssueTestUtils.zero(dut.io.memFeedback)
      for (exu <- loads) dut.io.IQValidNumVec(exu.exuIdx).expect(1.U)

      feedback(portLane = 0, instructionLane = 0, release = false, late = true)
      tick()
      IssueTestUtils.zero(dut.io.memFeedback)
      for (_ <- 0 until 8) tick()
      issued(0) shouldBe 2
      issued(1) shouldBe 1

      feedback(portLane = 0, instructionLane = 0, release = true, late = false)
      tick()
      IssueTestUtils.zero(dut.io.memFeedback)
      dut.io.IQValidNumVec(loads(0).exuIdx).expect(0.U)
      dut.io.IQValidNumVec(loads(1).exuIdx).expect(1.U)
      feedback(portLane = 1, instructionLane = 1, release = true, late = true)
      tick()
      IssueTestUtils.zero(dut.io.memFeedback)
      for (exu <- loads) dut.io.IQValidNumVec(exu.exuIdx).expect(0.U)
      dut.io.IQValidNumVec(AnsIssueParams.exuIdxOf("STA0")).expect(0.U)
      dut.io.IQValidNumVec(AnsIssueParams.exuIdxOf("STD0")).expect(0.U)
    }
  }

  it should "issue STA without waiting for store data and feed store data to STD" in {
    test(new AnsSchedulerMem(params, schd)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      idle(dut)

      enqueueStore(dut, staEnq, addrReady = true, dataReady = false)

      // STA tracks only the address source and can issue while store data is unavailable.
      firstIssue(dut, staDeq) shouldBe Some((addrPreg, SrcType.integer))
      firstIssue(dut, stdDeq, cycles = 4) shouldBe None

      // Waking store data makes STD slot0, copied from original slot1, ready.
      dut.io.writeBackWakeup(0).valid.poke(true.B)
      dut.io.writeBackWakeup(0).bits.intWen.poke(true.B)
      dut.io.writeBackWakeup(0).bits.pdest.poke(dataPreg.U)
      dut.clock.step()
      dut.io.writeBackWakeup(0).valid.poke(false.B)

      firstIssue(dut, stdDeq) shouldBe Some((dataPreg, SrcType.integer))
    }
  }

  it should "backpressure Dispatch until both STA and STD have room" in {
    test(new AnsSchedulerMem(params, schd)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      idle(dut)

      // With both sources waiting, queues fill without issuing.
      dut.io.fromDispatch(staEnq).valid.poke(true.B)
      storeUop(dut.io.fromDispatch(staEnq).bits, addrReady = false, dataReady = false)

      var enqueued = 0
      while (enqueued < 40 && dut.io.fromDispatch(staEnq).ready.peek().litToBoolean) {
        dut.clock.step()
        enqueued += 1
      }
      dut.io.fromDispatch(staEnq).valid.poke(false.B)

      enqueued should be < 40
      enqueued should be > 0
      dut.io.fromDispatch(staEnq).ready.expect(false.B, "both queues are full")

      // Wake only addresses: STA drains but STD remains full, keeping Dispatch backpressured.
      dut.io.writeBackWakeup(0).valid.poke(true.B)
      dut.io.writeBackWakeup(0).bits.intWen.poke(true.B)
      dut.io.writeBackWakeup(0).bits.pdest.poke(addrPreg.U)
      val staPending = Array(false, false)
      for (_ <- 0 until 40) {
        answerDeq(dut, staPending)
        dut.clock.step()
      }
      dut.io.writeBackWakeup(0).valid.poke(false.B)
      dut.io.fromDispatch(staEnq).ready.expect(false.B, "STD still full")

      // Wake store data next: STD drains and backpressure clears.
      dut.io.writeBackWakeup(0).valid.poke(true.B)
      dut.io.writeBackWakeup(0).bits.intWen.poke(true.B)
      dut.io.writeBackWakeup(0).bits.pdest.poke(dataPreg.U)
      val stdPending = Array(false, false)
      for (_ <- 0 until 40) {
        answerDeq(dut, stdPending)
        dut.clock.step()
      }
      dut.io.writeBackWakeup(0).valid.poke(false.B)
      dut.io.fromDispatch(staEnq).ready.expect(true.B, "both queues have room")
    }
  }

  it should "accept a held store exactly once on both sides after asymmetric backpressure" in {
    test(new AnsSchedulerMem(params, schd)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val sta = AnsIssueParams.exuIdxOf("STA0")
      val std = AnsIssueParams.exuIdxOf("STD0")
      // Both directions and both input lanes; upstream valid stays high while blocked.
      for {
        drainSta <- Seq(true, false)
        slot     <- 0 until 2
      } {
        idle(dut)
        dut.reset.poke(true.B); dut.clock.step(2); dut.reset.poke(false.B)
        val input        = dut.io.fromDispatch(schd.dispatchPortOf("STA0", slot))
        val pending      = Array(false, false)
        val seen         = Array.fill(2)(scala.collection.mutable.ArrayBuffer.empty[Int])
        def tick(): Unit = {
          for ((port, i) <- Seq(staDeq, stdDeq).zipWithIndex if dut.io.deq(port).valid.peek().litToBoolean)
            seen(i) += dut.io.deq(port).bits.common.robIdx.peek().litValue.toInt
          answerDeq(dut, pending)
          dut.clock.step()
        }
        storeUop(input.bits, addrReady = false, dataReady = false)
        input.valid.poke(true.B)
        var count        = 0
        while (count < 32 && input.ready.peek().litToBoolean) {
          count += 1; input.bits.robIdx.poke(count.U); tick()
        }
        count should be > 0; count should be < 32
        input.valid.poke(false.B)
        dut.io.writeBackWakeup(0).valid.poke(true.B)
        dut.io.writeBackWakeup(0).bits.intWen.poke(true.B)
        dut.io.writeBackWakeup(0).bits.pdest.poke((if (drainSta) addrPreg else dataPreg).U)
        for (_ <- 0 until 40) tick()
        dut.io.writeBackWakeup(0).valid.poke(false.B)
        val drained      = if (drainSta) sta else std
        val blocked      = if (drainSta) std else sta
        dut.io.IQValidNumVec(drained).expect(0.U)
        dut.io.IQValidNumVec(blocked).expect(count.U)

        // A new request waits with unchanged valid/bits; neither child may enqueue it.
        storeUop(input.bits, addrReady = false, dataReady = false)
        input.bits.robIdx.poke(60.U); input.valid.poke(true.B)
        for (_ <- 0 until 6) {
          input.ready.expect(false.B); tick()
          dut.io.IQValidNumVec(drained).expect(0.U)
          dut.io.IQValidNumVec(blocked).expect(count.U)
        }
        dut.io.writeBackWakeup(0).valid.poke(true.B)
        dut.io.writeBackWakeup(0).bits.intWen.poke(true.B)
        dut.io.writeBackWakeup(0).bits.pdest.poke((if (drainSta) dataPreg else addrPreg).U)
        var accepted = false
        for (_ <- 0 until 40) {
          val fire = input.valid.peek().litToBoolean && input.ready.peek().litToBoolean
          tick()
          if (fire) { accepted shouldBe false; accepted = true; input.valid.poke(false.B) }
        }
        accepted shouldBe true
        // Wake the other half of the new request and let both queues drain.
        dut.io.writeBackWakeup(0).bits.pdest.poke((if (drainSta) addrPreg else dataPreg).U)
        for (_ <- 0 until 40) tick()
        dut.io.writeBackWakeup(0).valid.poke(false.B)
        for (side <- seen) side.sorted.toSeq shouldBe ((1 to count) :+ 60)
        dut.io.IQValidNumVec(sta).expect(0.U); dut.io.IQValidNumVec(std).expect(0.U)
      }
    }
  }
}
