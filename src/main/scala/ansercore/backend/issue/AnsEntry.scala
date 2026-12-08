/* Issue-queue entry shared by EnqEntry and ComplexEntry. EnqEntry accepts Dispatch and rechecks the preceding
 * cycle's wakeups one cycle after enqueue. ComplexEntry receives whole-entry transfers directly from EnqEntry. All
 * entries support speculative IQ wakeup and same-cycle forwarding source decay.
 */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.mem._
import ansercore.backend.rename.AnsRenameRedirect

/** Registered enqueue-boundary events, present only on enqueue entries. */
class AnsEnqWakeupHistory(val params: BundleParams, val iq: AnsIssueQueueParams) extends Bundle {
  val wb          = Vec(iq.wbWakeUpCount, Valid(new AnsWbWakeUp(params)))
  val iqWakeup    = Vec(iq.wakeupSourceExuIdx.size, Valid(new AnsIqWakeUp(params)))
  val loadCancel  = Vec(params.loadPipelineWidth, new LoadCancel)
  val data0Cancel = Vec(AnsIssueParams.nExu, Bool())
}

class AnsEntryIO(
  val params: BundleParams = BundleParams(),
  val iq:     AnsIssueQueueParams,
  val isEnq:  Boolean,
) extends Bundle {
  val enq      = Flipped(Valid(new AnsEntryBundle(params, iq)))
  val transSel = Input(Bool())

  val flush = Input(Valid(new AnsRenameRedirect(params)))

  val wakeUpFromWB = Vec(iq.wbWakeUpCount, Flipped(Valid(new AnsWbWakeUp(params))))
  val wakeUpFromIQ = Vec(iq.wakeupSourceExuIdx.size, Flipped(Valid(new AnsIqWakeUp(params))))
  val data0Cancel  = Input(Vec(AnsIssueParams.nExu, Bool()))
  val ldCancel     = Vec(params.loadPipelineWidth, Flipped(new LoadCancel))

  val history = Option.when(isEnq)(Input(new AnsEnqWakeupHistory(params, iq)))

  val data0Resp   = Vec(iq.numDeq, Flipped(Valid(new IssueEntryResponse(params))))
  val data1Resp   = Vec(iq.numDeq, Flipped(Valid(new IssueEntryResponse(params))))
  val memFeedback = Option.when(iq.needsMemFeedback)(Input(Vec(iq.numDeq, new AnsMemFeedbackPorts(params))))

  val deqSel          = Input(Bool())
  val deqPortIdxWrite = Input(UInt(math.max(1, log2Ceil(iq.numDeq)).W))

  val valid          = Output(Bool())
  val issued         = Output(Bool())
  val canIssue       = Output(Bool())
  val fuType         = Output(FuType())
  val robIdx         = Output(UInt(params.robIndexWidth.W))
  val dataSources    = Vec(iq.numSrc, Output(DataSource()))
  val exuSources     = Vec(iq.numSrc, Output(UInt(log2Ceil(params.maxExuCount + 1).W)))
  val loadDependency = Vec(params.loadPipelineWidth, Output(UInt(params.loadDependencyWidth.W)))

  val entry        = Valid(new AnsEntryBundle(params, iq))
  val transEntry   = Valid(new AnsEntryBundle(params, iq))
  val enqReady     = Output(Bool())
  val cancelBypass = Output(Bool())
  val isFirstIssue = Output(Bool())
}

/** Combinational hits: raw IQ hits drive selection; filtered hits update stored state. */
class AnsSrcWakeupInfo(val params: BundleParams) extends Bundle {
  val iqRaw          = Bool()
  val iqValid        = Bool()
  val wb             = Bool()
  val dependency     = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))
  val nextDependency = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))
  val exuSource      = UInt(log2Ceil(params.maxExuCount + 1).W)
}

class AnsEntry(
  val params: BundleParams = BundleParams(),
  val iq:     AnsIssueQueueParams,
  val isEnq:  Boolean,
) extends Module {
  iq.validate(params)
  val io         = IO(new AnsEntryIO(params, iq, isEnq))
  val validReg   = RegInit(false.B)
  val entryReg   = Reg(new AnsEntryBundle(params, iq))
  val enqFire    = io.enq.valid && io.enqReady
  val firstCycle = RegNext(enqFire, false.B)
  val status     = entryReg.status
  val flushed    = AnsIssueUtils.needFlush(status.robIdx, io.flush)

  def shift(dep:      Vec[UInt]): Vec[UInt]                                     = AnsIssueUtils.shiftLoadDependency(dep)
  def any(xs:         Seq[Bool]): Bool                                          = xs.foldLeft(false.B)(_ || _)
  def zeroSource(src: AnsSrcStatus): Bool                                       = SrcType.isInteger(src.srcType) && src.psrc === 0.U
  def srcMatch(src: AnsSrcStatus, pdest: UInt, intWen: Bool, fpWen: Bool): Bool =
    !zeroSource(src) && pdest === src.psrc &&
      ((SrcType.isInteger(src.srcType) && intWen) || (SrcType.isFloating(src.srcType) && fpWen))

  def wakeupInfo(
    slot:   Int,
    src:    AnsSrcStatus,
    ws:     Vec[Valid[AnsIqWakeUp]],
    wb:     Vec[Valid[AnsWbWakeUp]],
    cancel: Vec[Bool],
    ld:     Vec[LoadCancel],
  ): AnsSrcWakeupInfo = {
    val result = WireInit(0.U.asTypeOf(new AnsSrcWakeupInfo(params)))
    val raw    = ws.zip(iq.wakeupSourceExuIdx).map { case (w, e) =>
      if (iq.sourceCanWakeFrom(slot, e)) w.valid && srcMatch(src, w.bits.pdest, w.bits.intWen, w.bits.fpWen)
      else false.B
    }
    if (raw.nonEmpty) {
      val effective = raw.zip(ws).zip(iq.wakeupSourceExuIdx).map { case ((hit, w), e) =>
        hit && !(cancel(e) && w.bits.is0Lat) && !LoadShouldCancel(w.bits.loadDependency, ld)
      }
      val validHit  = any(effective)
      val winner    = PriorityEncoderOH(Mux(validHit, VecInit(effective).asUInt, VecInit(raw).asUInt))
      val w         = Mux1H(winner, ws.map(_.bits))
      result.iqRaw          := any(raw)
      result.iqValid        := validHit
      result.dependency     := w.loadDependency
      result.nextDependency := Mux1H(
        winner,
        ws.zip(iq.wakeupSourceExuIdx).map { case (wake, e) =>
          AnsIssueUtils.wakeupDependency(wake.bits.loadDependency, AnsIssueParams.loadLane(e))
        },
      )
      result.exuSource      := Mux1H(winner, iq.wakeupSourceExuIdx.map(e => (e + 1).U))
    }
    result.wb := any(wb.map(w => w.valid && srcMatch(src, w.bits.pdest, w.bits.intWen, w.bits.fpWen)))
    result
  }

  // Apply historical rechecks to form current state only in the first cycle after enqueue.
  val currentStatus = WireInit(status)
  for {
    history <- io.history
    s       <- 0 until iq.numSrc
  } {
    val src     = status.srcStatus(s)
    val hist    = wakeupInfo(s, src, history.iqWakeup, history.wb, history.data0Cancel, history.loadCancel)
    val histDep = hist.nextDependency
    when(firstCycle) {
      when(hist.wb) {
        currentStatus.srcStatus(s).srcState          := SourceState.ready.U
        currentStatus.srcStatus(s).dataSources       := DataSource.registerFile.U
        currentStatus.srcStatus(s).exuSources        := 0.U
        currentStatus.srcStatus(s).srcLoadDependency := 0.U.asTypeOf(histDep)
      }.elsewhen(hist.iqValid && !LoadShouldCancel(histDep, io.ldCancel)) {
        currentStatus.srcStatus(s).srcState          := SourceState.ready.U
        currentStatus.srcStatus(s).dataSources       := DataSource.bypass.U
        currentStatus.srcStatus(s).exuSources        := hist.exuSource
        currentStatus.srcStatus(s).srcLoadDependency := histDep
      }
    }
  }

  val selResp      = WireDefault(0.U.asTypeOf(Valid(new IssueEntryResponse(params))))
  when(validReg && status.issued) {
    when(status.issueTimer === AnsIssueTimer.data0.U) {
      selResp := (if (iq.numDeq == 1) io.data0Resp(0) else io.data0Resp(status.deqPortIdx))
    }.elsewhen(status.issueTimer === AnsIssueTimer.data1.U) {
      selResp := (if (iq.numDeq == 1) io.data1Resp(0) else io.data1Resp(status.deqPortIdx))
    }
  }
  io.memFeedback.foreach { ports =>
    val responses = ports.flatMap(_.responses)
    val hits      = responses.map { r =>
      val feedback = r.bits
      r.valid && feedback.robIdx === entryReg.status.robIdx &&
      feedback.robUopIdx === entryReg.payload.robUopIdx && feedback.lqIdx === entryReg.payload.lqIdx &&
      feedback.sqIdx === entryReg.payload.sqIdx
    }
    val waiting   = validReg && status.issued && status.issueTimer >= AnsIssueTimer.afterDataPath.U && !flushed
    when(waiting) {
      assert(PopCount(VecInit(hits)) <= 1.U, "multiple terminal LSU feedbacks for one IQ attempt")
      when(VecInit(hits).asUInt.orR) {
        val feedback = Mux1H(hits, responses.map(_.bits))
        selResp.valid       := true.B
        selResp.bits.fuType := status.fuType
        selResp.bits.resp   := Mux(
          feedback.action === AnsMemFeedbackAction.releaseIq,
          IssueRespType.success.U,
          IssueRespType.block.U,
        )
      }
    }
    when(validReg && !flushed && VecInit(hits).asUInt.orR) {
      assert(waiting, "LSU feedback must terminate a pending IQ attempt exactly once")
    }
  }
  val respSuccess  = selResp.valid && IssueRespType.isSuccess(selResp.bits.resp)
  val respBlock    = selResp.valid && IssueRespType.isBlocked(selResp.bits.resp)
  val entryUpdate  = WireInit(entryReg)
  val issueStatus  = WireInit(currentStatus)
  val sourceReady  = Wire(Vec(iq.numSrc, Bool()))
  val cancelSource = Wire(Vec(iq.numSrc, Bool()))

  for (s <- 0 until iq.numSrc) {
    val src           = currentStatus.srcStatus(s)
    val next          = entryUpdate.status.srcStatus(s)
    val out           = issueStatus.srcStatus(s)
    val wake          = wakeupInfo(s, src, io.wakeUpFromIQ, io.wakeUpFromWB, io.data0Cancel, io.ldCancel)
    val inherentReady = !SrcType.isRegister(src.srcType) || zeroSource(src)
    val oldLoadCancel = LoadShouldCancel(src.srcLoadDependency, io.ldCancel)
    val issueDep      = Mux(wake.iqRaw, wake.dependency, src.srcLoadDependency)
    cancelSource(s) := !inherentReady && LoadShouldCancel(issueDep, io.ldCancel)
    sourceReady(s)  := inherentReady || SourceState.isReady(src.srcState) || wake.iqRaw

    // Current raw hits preserve the forwarding producer identity; the consumer's data0 blocks zero-latency failures.
    out.dataSources       := Mux(wake.iqRaw, DataSource.forward.U, src.dataSources)
    out.exuSources        := Mux(wake.iqRaw, wake.exuSource, src.exuSources)
    out.srcLoadDependency := Mux(
      inherentReady,
      0.U.asTypeOf(issueDep),
      Mux(wake.iqRaw, wake.nextDependency, shift(issueDep)),
    )

    next                   := src
    next.srcState          := Mux(
      inherentReady || wake.wb || wake.iqValid,
      SourceState.ready.U,
      Mux(oldLoadCancel, SourceState.waiting.U, src.srcState),
    )
    next.dataSources       := Mux(
      wake.wb,
      DataSource.registerFile.U,
      Mux(
        wake.iqValid,
        DataSource.bypass.U,
        Mux(
          DataSource.readForward(src.dataSources),
          DataSource.bypass.U,
          Mux(DataSource.readBypass(src.dataSources), DataSource.registerFile.U, src.dataSources),
        ),
      ),
    )
    next.exuSources        := Mux(wake.wb, 0.U, Mux(wake.iqValid, wake.exuSource, src.exuSources))
    next.srcLoadDependency := Mux(
      inherentReady || wake.wb,
      0.U.asTypeOf(issueDep),
      Mux(wake.iqValid, wake.nextDependency, shift(src.srcLoadDependency)),
    )
  }
  val anyLoadCancel = cancelSource.asUInt.orR
  val issuedNext    = Mux(respBlock || anyLoadCancel, false.B, Mux(io.deqSel, true.B, status.issued))
  entryUpdate.status.issued     := issuedNext
  entryUpdate.status.hasIssued  := status.hasIssued || io.deqSel
  entryUpdate.status.issueTimer := Mux(
    io.deqSel,
    AnsIssueTimer.data0.U,
    Mux(
      issuedNext && status.issued,
      Mux(status.issueTimer === AnsIssueTimer.saturated.U, status.issueTimer, status.issueTimer + 1.U),
      AnsIssueTimer.saturated.U,
    ),
  )
  entryUpdate.status.deqPortIdx := Mux(io.deqSel, io.deqPortIdxWrite, Mux(issuedNext, status.deqPortIdx, 0.U))

  when(enqFire) {
    entryReg := io.enq.bits
    validReg := true.B
  }.otherwise {
    entryReg := entryUpdate
    when(flushed || (respSuccess && !anyLoadCancel) || io.transSel)(validReg := false.B)
  }

  io.valid  := validReg
  io.issued := status.issued
  val canIssueBypass = sourceReady.asUInt.andR && !status.issued
  io.canIssue          := validReg && canIssueBypass && !flushed
  io.fuType            := status.fuType
  io.robIdx            := status.robIdx
  io.dataSources       := VecInit(issueStatus.srcStatus.map(_.dataSources))
  io.exuSources        := VecInit(issueStatus.srcStatus.map(_.exuSources))
  io.loadDependency    := AnsIssueUtils.mergeLoadDependency(issueStatus.srcStatus.map(_.srcLoadDependency))
  io.entry.valid       := validReg
  io.entry.bits        := entryReg
  io.entry.bits.status := issueStatus
  io.transEntry.valid  := validReg && !flushed && !status.issued
  io.transEntry.bits   := entryUpdate
  io.enqReady          := !validReg || io.transSel
  io.cancelBypass      := validReg && anyLoadCancel
  io.isFirstIssue      := !status.hasIssued
}
