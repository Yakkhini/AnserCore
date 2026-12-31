// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Issue-queue entry shared by EnqEntry and ComplexEntry. EnqEntry accepts Dispatch and rechecks the preceding
 * cycle's wakeups one cycle after enqueue. ComplexEntry receives whole-entry transfers directly from EnqEntry. All
 * entries support speculative IQ wakeup and same-cycle forwarding source decay.
 */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles.{IssueQueueParams => _, _}
import ansercore.mem._
import ansercore.backend.rename.RenameRedirect

/** Registered enqueue-boundary events, present only on enqueue entries. */
class EnqWakeupHistory(val params: BundleParams, val iq: IssueQueueParams) extends Bundle {
  val wb          = Vec(iq.wbWakeUpCount, Valid(new WBWakeUp(params)))
  val iqWakeup    = Vec(iq.wakeupSourceEXUIdx.size, Valid(new IQWakeUp(params)))
  val loadCancel  = Vec(params.loadPipelineWidth, new LoadCancel)
  val data0Cancel = Vec(IssueParams.nEXU, Bool())
}

class EntryIO(
  val params: BundleParams = BundleParams(),
  val iq:     IssueQueueParams,
  val isEnq:  Boolean,
) extends Bundle {
  val enq        = Flipped(Valid(new EntryBundle(params, iq)))
  val transSel   = Input(Bool())
  // A transfer can coincide with WB. Carry its hits beside the selected payload.
  val movedWB    = Option.when(!isEnq)(Input(UInt(iq.numSrc.W)))
  val transferWB = Option.when(isEnq)(Output(UInt(iq.numSrc.W)))

  val flush = Input(Valid(new RenameRedirect(params)))

  val wakeUpFromWB = Vec(iq.wbWakeUpCount, Flipped(Valid(new WBWakeUp(params))))
  val wakeUpFromIQ = Vec(iq.wakeupSourceEXUIdx.size, Flipped(Valid(new IQWakeUp(params))))
  val data0Cancel  = Input(Vec(IssueParams.nEXU, Bool()))
  val ldCancel     = Vec(params.loadPipelineWidth, Flipped(new LoadCancel))

  val history = Option.when(isEnq)(Input(new EnqWakeupHistory(params, iq)))

  val data0Resp   = Vec(iq.numDeq, Flipped(Valid(new IssueEntryResponse(params))))
  val data1Resp   = Vec(iq.numDeq, Flipped(Valid(new IssueEntryResponse(params))))
  val memFeedback = Option.when(iq.needsMemFeedback)(Input(Vec(iq.numDeq, new MemFeedbackPorts(params))))

  val deqSel          = Input(Bool())
  val deqPortIdxWrite = Input(UInt(math.max(1, log2Ceil(iq.numDeq)).W))

  val valid          = Output(Bool())
  val issued         = Output(Bool())
  val nextValid      = Output(Bool())
  val nextIssued     = Output(Bool())
  val canIssue       = Output(Bool())
  val fuType         = Output(FUType())
  val robIdx         = Output(UInt(params.robIndexWidth.W))
  val dataSources    = Vec(iq.numSrc, Output(DataSource()))
  val forwardMask    = Output(UInt(IssueParams.zeroLatencySources.size.W))
  val exuSources     = Vec(iq.numSrc, Output(UInt(log2Ceil(params.maxEXUCount + 1).W)))
  val loadDependency = Vec(params.loadPipelineWidth, Output(UInt(params.loadDependencyWidth.W)))

  val entry        = Valid(new EntryBundle(params, iq))
  val transEntry   = Valid(new EntryBundle(params, iq))
  val enqReady     = Output(Bool())
  val cancelBypass = Output(Bool())
  val isFirstIssue = Output(Bool())
}

/** Combinational hits: raw IQ hits drive selection; filtered hits update stored state. */
class SrcWakeupInfo(val params: BundleParams) extends Bundle {
  val savedSource     = UInt(log2Ceil(params.maxEXUCount + 1).W)
  val savedDependency = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))
  val nextCancelled   = Bool()
  val loadCancelled   = Bool()
  val zeroSources     = UInt(IssueParams.zeroLatencySources.size.W)
  val iqRaw           = Bool()
  val iqValid         = Bool()
  val wb              = Bool()
  val dependency      = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))
  val nextDependency  = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))
  val exuSource       = UInt(log2Ceil(params.maxEXUCount + 1).W)
}

/** Only raw matches participate in age selection. Isolate the comparator array from the later cancellation and metadata
  * selection logic.
  */
private[issue] class IssueMatch(params: BundleParams, iq: IssueQueueParams) extends Module {
  val io    = IO(new Bundle {
    val status = Input(Vec(iq.numSrc, new SrcStatus(params)))
    val wake   = Input(Vec(iq.wakeupSourceEXUIdx.size, Valid(new IQWakeUp(params))))
    val hits   = Output(Vec(iq.numSrc, Vec(iq.wakeupSourceEXUIdx.size, Bool())))
    val ready  = Output(Bool())
  })
  val ready = io.status.zipWithIndex.map { case (src, s) =>
    val int  = SrcType.isInteger(src.srcType)
    val fp   = SrcType.isFloating(src.srcType)
    val zero = int && src.psrc === 0.U
    for ((e, i) <- iq.wakeupSourceEXUIdx.zipWithIndex) {
      val w = io.wake(i)
      io.hits(s)(i) := iq.sourceCanWakeFrom(s, e).B && w.valid && !zero && w.bits.pdest === src.psrc &&
        ((int && w.bits.intWen) || (fp && w.bits.fpWen))
    }
    !SrcType.isRegister(src.srcType) || zero || SourceState.isReady(src.srcState) ||
    io.hits(s).foldLeft(false.B)(_ || _)
  }
  io.ready := ready.reduce(_ && _)
}

class Entry(
  val params:     BundleParams = BundleParams(),
  val iq:         IssueQueueParams,
  val isEnq:      Boolean,
  captureHistory: Boolean      = false,
) extends Module {
  iq.validate(params)
  val io       = IO(new EntryIO(params, iq, isEnq))
  val validReg = RegInit(false.B)
  // Keep the late writeback hit separate from the speculative payload
  // across migration. Resolve it before any read of the new entry.
  val written  = Reg(UInt(iq.numSrc.W))
  val wbHits   = Wire(Vec(iq.numSrc, Bool()))
  io.transferWB.foreach(_ := wbHits.asUInt)

  private def applyWB(bits: EntryBundle): EntryBundle = {
    val data = WireInit(bits)
    for ((src, hit) <- data.status.srcStatus.zip(written.asBools)) {
      when(hit) {
        src.srcState          := SourceState.Ready.U
        src.dataSources       := DataSource.RegisterFile.U
        src.exuSources        := 0.U
        src.srcLoadDependency := 0.U.asTypeOf(src.srcLoadDependency)
      }
    }
    data
  }
  val stored                                          = Reg(new EntryBundle(params, iq))
  val entryReg                                        = applyWB(stored)
  val enqFire                                         = io.enq.valid && io.enqReady
  val firstCycle                                      = RegNext(enqFire, false.B)
  val status                                          = entryReg.status
  val flushed                                         = IssueUtils.flushByIndex(status.robIdx, io.flush)

  def shift(dep:      Vec[UInt]): Vec[UInt]                                  = IssueUtils.shiftLoadDependency(dep)
  def any(xs:         Seq[Bool]): Bool                                       = if (xs.isEmpty) false.B else VecInit(xs).asUInt.orR
  def zeroSource(src: SrcStatus): Bool                                       = SrcType.isInteger(src.srcType) && src.psrc === 0.U
  def srcMatch(src: SrcStatus, pdest: UInt, intWen: Bool, fpWen: Bool): Bool =
    !zeroSource(src) && pdest === src.psrc &&
      ((SrcType.isInteger(src.srcType) && intWen) || (SrcType.isFloating(src.srcType) && fpWen))

  def wakeupInfo(
    slot:    Int,
    src:     SrcStatus,
    ws:      Vec[Valid[IQWakeUp]],
    wb:      Vec[Valid[WBWakeUp]],
    cancel:  Vec[Bool],
    ld:      Vec[LoadCancel],
    matches: Option[Seq[Bool]] = None,
  ): SrcWakeupInfo = {
    val result = WireInit(0.U.asTypeOf(new SrcWakeupInfo(params)))
    val raw    = matches.getOrElse(ws.zip(iq.wakeupSourceEXUIdx).map { case (w, e) =>
      if (iq.sourceCanWakeFrom(slot, e)) w.valid && srcMatch(src, w.bits.pdest, w.bits.intWen, w.bits.fpWen)
      else false.B
    })
    if (raw.nonEmpty) {
      val usable        = raw.zip(ws).map { case (hit, w) =>
        hit && !LoadShouldCancel(w.bits.loadDependency, ld)
      }
      val effective     = usable.zip(ws).zip(iq.wakeupSourceEXUIdx).map { case ((hit, w), e) =>
        hit && !(cancel(e) && w.bits.is0Lat)
      }
      val validHit      = any(effective)
      // Preserve the raw forwarding identity when every matching producer was cancelled.
      val rawWinner     = PriorityEncoderOH(VecInit(raw).asUInt)
      val rawLoadCancel = Mux1H(rawWinner, ws.map(w => LoadShouldCancel(w.bits.loadDependency, ld)))
      result.loadCancelled := rawLoadCancel
      val winner = VecInit(effective.indices.map { i =>
        val earlier = any(effective.take(i))
        (effective(i) && !earlier) || (rawWinner(i) && !validHit)
      }).asUInt
      result.zeroSources := VecInit(IssueParams.zeroLatencySources.map { e =>
        val index = iq.wakeupSourceEXUIdx.indexOf(e)
        if (index >= 0 && iq.sourceCanWakeFrom(slot, e)) winner(index) else false.B
      }).asUInt
      val w      = Mux1H(winner, ws.map(_.bits))
      result.iqRaw      := any(raw)
      result.iqValid    := validHit
      result.dependency := w.loadDependency
      val shifted  = ws.zip(iq.wakeupSourceEXUIdx).map { case (wake, e) =>
        IssueUtils.wakeupDependency(wake.bits.loadDependency, IssueParams.loadLane(e))
      }
      // Stored state never consumes a cancelled producer. Its mux need
      // not wait for the fallback to the first raw forwarding match.
      val accepted = PriorityEncoderOH(VecInit(effective).asUInt)
      result.savedSource     := Mux1H(accepted, iq.wakeupSourceEXUIdx.map(e => (e + 1).U))
      result.savedDependency := Mux1H(accepted, shifted)
      result.nextDependency  := Mux1H(winner, shifted)
      result.nextCancelled   := Mux1H(winner, shifted.map(dep => LoadShouldCancel(dep, io.ldCancel)))
      result.exuSource       := Mux1H(winner, iq.wakeupSourceEXUIdx.map(e => (e + 1).U))
    }
    // Keep the register domain check for mixed sources, including I2F and store data.
    result.wb := any(iq.wbSourcesFor(slot).map { index =>
      val w = wb(index)
      w.valid && srcMatch(src, w.bits.pdest, w.bits.intWen, w.bits.fpWen)
    })
    result
  }

  // Apply historical rechecks to form current state only in the first cycle after enqueue.
  val currentStatus = WireInit(status)
  for {
    history <- io.history
    s       <- 0 until iq.numSrc
  } {
    val src     = status.srcStatus(s)
    val ref     = wakeupInfo(s, src, history.iqWakeup, history.wb, history.data0Cancel, history.loadCancel)
    // Compare the incoming physical address at enqueue. A load can still
    // be cancelled one cycle later, so recheck the aged dependency then.
    val hist    = if (captureHistory) {
      val incoming = io.enq.bits.status.srcStatus(s)
      val hit      = wakeupInfo(s, incoming, io.wakeUpFromIQ, io.wakeUpFromWB, io.data0Cancel, io.ldCancel)
      val saved    = RegNext(hit)
      val event    = WireInit(saved)
      event.nextCancelled := LoadShouldCancel(saved.nextDependency, io.ldCancel)
      when(firstCycle) {
        assert(event.wb === ref.wb && event.iqValid === ref.iqValid, "enqueue wakeup validity changed")
        when(ref.iqValid) {
          assert(
            event.exuSource === ref.exuSource && event.nextDependency === ref.nextDependency,
            "enqueue wakeup identity changed",
          )
        }
      }
      event
    } else ref
    val histDep = hist.nextDependency
    when(firstCycle) {
      when(hist.wb) {
        currentStatus.srcStatus(s).srcState          := SourceState.Ready.U
        currentStatus.srcStatus(s).dataSources       := DataSource.RegisterFile.U
        currentStatus.srcStatus(s).exuSources        := 0.U
        currentStatus.srcStatus(s).srcLoadDependency := 0.U.asTypeOf(histDep)
      }.elsewhen(hist.iqValid && !hist.nextCancelled) {
        currentStatus.srcStatus(s).srcState          := SourceState.Ready.U
        currentStatus.srcStatus(s).dataSources       := DataSource.Bypass.U
        currentStatus.srcStatus(s).exuSources        := hist.exuSource
        currentStatus.srcStatus(s).srcLoadDependency := histDep
      }
    }
  }

  val selResp          = WireDefault(0.U.asTypeOf(Valid(new IssueEntryResponse(params))))
  when(validReg && status.issued) {
    when(status.issueTimer === IssueTimer.Data0.U) {
      selResp := (if (iq.numDeq == 1) io.data0Resp(0) else io.data0Resp(status.deqPortIdx))
    }.elsewhen(status.issueTimer === IssueTimer.Data1.U) {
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
    val waiting   = validReg && status.issued && status.issueTimer >= IssueTimer.AfterDataPath.U && !flushed
    when(waiting) {
      assert(PopCount(VecInit(hits)) <= 1.U, "multiple terminal LSU feedbacks for one IQ attempt")
      when(VecInit(hits).asUInt.orR) {
        val feedback = Mux1H(hits, responses.map(_.bits))
        selResp.valid       := true.B
        selResp.bits.fuType := status.fuType
        selResp.bits.resp   := Mux(
          feedback.action === MemFeedbackAction.releaseIq,
          IssueRespType.Success.U,
          IssueRespType.Block.U,
        )
      }
    }
    when(validReg && !flushed && VecInit(hits).asUInt.orR) {
      assert(waiting, "LSU feedback must terminate a pending IQ attempt exactly once")
    }
  }
  val respSuccess      = selResp.valid && IssueRespType.isSuccess(selResp.bits.resp)
  val respBlock        = selResp.valid && IssueRespType.isBlocked(selResp.bits.resp)
  val entryUpdate      = WireInit(entryReg)
  private val rawMatch = Module(new IssueMatch(params, iq))
  rawMatch.io.status := currentStatus.srcStatus
  rawMatch.io.wake   := io.wakeUpFromIQ
  val issueStatus  = WireInit(currentStatus)
  val sourceReady  = Wire(Vec(iq.numSrc, Bool()))
  val forwardMasks = Wire(Vec(iq.numSrc, UInt(IssueParams.zeroLatencySources.size.W)))
  val cancelSource = Wire(Vec(iq.numSrc, Bool()))

  for (s <- 0 until iq.numSrc) {
    val src           = currentStatus.srcStatus(s)
    val next          = entryUpdate.status.srcStatus(s)
    val out           = issueStatus.srcStatus(s)
    val wake          =
      wakeupInfo(s, src, io.wakeUpFromIQ, io.wakeUpFromWB, io.data0Cancel, io.ldCancel, Some(rawMatch.io.hits(s)))
    val inherentReady = !SrcType.isRegister(src.srcType) || zeroSource(src)
    val oldLoadCancel = LoadShouldCancel(src.srcLoadDependency, io.ldCancel)
    val issueDep      = Mux(wake.iqRaw, wake.dependency, src.srcLoadDependency)
    // An effective hit has already passed the load cancellation test. If all
    // matches failed, use the raw priority winner, including its dependency.
    val pendingCancel = Mux(wake.iqRaw, wake.loadCancelled, !inherentReady && oldLoadCancel)
    cancelSource(s) := pendingCancel && !wake.iqValid
    when(validReg) {
      assert(
        cancelSource(s) === (!inherentReady && LoadShouldCancel(issueDep, io.ldCancel)),
        "issue cancellation does not match the selected dependency",
      )
    }
    sourceReady(s)  := inherentReady || SourceState.isReady(src.srcState) || wake.iqRaw

    // Current raw hits preserve the forwarding producer identity; the consumer's data0 blocks zero-latency failures.
    val saved = VecInit(
      IssueParams.zeroLatencySources.map(e => DataSource.readForward(src.dataSources) && src.exuSources === (e + 1).U)
    )
    forwardMasks(s)       := Mux(wake.iqRaw, wake.zeroSources, saved.asUInt)
    out.dataSources       := Mux(wake.iqRaw, DataSource.Forward.U, src.dataSources)
    out.exuSources        := Mux(wake.iqRaw, wake.exuSource, src.exuSources)
    out.srcLoadDependency := Mux(
      inherentReady,
      0.U.asTypeOf(issueDep),
      Mux(wake.iqRaw, wake.nextDependency, shift(issueDep)),
    )

    next                   := src
    wbHits(s)              := wake.wb
    next.srcState          := Mux(
      inherentReady || wake.iqValid,
      SourceState.Ready.U,
      Mux(oldLoadCancel, SourceState.Waiting.U, src.srcState),
    )
    next.dataSources       := Mux(
      wake.iqValid || DataSource.readForward(src.dataSources),
      DataSource.Bypass.U,
      Mux(DataSource.readBypass(src.dataSources), DataSource.RegisterFile.U, src.dataSources),
    )
    next.exuSources        := wake.savedSource | Mux(wake.iqValid, 0.U, src.exuSources)
    next.srcLoadDependency := Mux(
      inherentReady,
      0.U.asTypeOf(issueDep),
      VecInit(wake.savedDependency.zip(shift(src.srcLoadDependency)).map { case (hit, old) =>
        hit | Mux(wake.iqValid, 0.U, old)
      }),
    )
    when(validReg && wake.iqValid) {
      assert(
        wake.savedSource === wake.exuSource && wake.savedDependency.asUInt === wake.nextDependency.asUInt,
        "the saved producer differs from the forwarded producer",
      )
    }
  }
  val anyLoadCancel = cancelSource.asUInt.orR
  val continuing    = status.issued && !respBlock && !anyLoadCancel
  val issuedNext    = continuing || (io.deqSel && !respBlock && !anyLoadCancel)
  val advance       = continuing && status.issueTimer =/= IssueTimer.Saturated.U
  val nextTimer     = Mux(advance, status.issueTimer +% 1.U, IssueTimer.Saturated.U)
  entryUpdate.status.issued     := issuedNext
  entryUpdate.status.hasIssued  := status.hasIssued || io.deqSel
  entryUpdate.status.issueTimer := Mux(io.deqSel, IssueTimer.Data0.U, nextTimer)
  entryUpdate.status.deqPortIdx := Mux(io.deqSel, io.deqPortIdxWrite, Mux(continuing, status.deqPortIdx, 0.U))

  io.nextValid  := enqFire || (validReg && !flushed && !(respSuccess && !anyLoadCancel) && !io.transSel)
  io.nextIssued := Mux(enqFire, io.enq.bits.status.issued, issuedNext)
  validReg      := io.nextValid
  written       := Mux(enqFire, io.movedWB.getOrElse(0.U), wbHits.asUInt)
  when(enqFire) {
    stored := io.enq.bits
  }.otherwise {
    stored := entryUpdate
  }

  io.valid  := validReg
  io.issued := status.issued
  val canIssueBypass = rawMatch.io.ready && !status.issued
  when(validReg)(assert(rawMatch.io.ready === sourceReady.asUInt.andR, "raw readiness mismatch"))
  io.canIssue          := validReg && canIssueBypass && !flushed
  io.fuType            := status.fuType
  io.robIdx            := status.robIdx
  io.dataSources       := VecInit(issueStatus.srcStatus.map(_.dataSources))
  io.forwardMask       := forwardMasks.reduce(_ | _)
  io.exuSources        := VecInit(issueStatus.srcStatus.map(_.exuSources))
  io.loadDependency    := IssueUtils.mergeLoadDependency(issueStatus.srcStatus.map(_.srcLoadDependency))
  io.entry.valid       := validReg
  io.entry.bits        := entryReg
  io.entry.bits.status := issueStatus
  io.transEntry.valid  := validReg && !flushed && !status.issued
  io.transEntry.bits   := entryUpdate
  if (isEnq) {
    // Only an unissued entry migrates. Prepare its timer and port directly
    // from this attempt without shifting an older outstanding transaction.
    val moved = io.transEntry.bits.status
    moved.issued     := io.deqSel && !anyLoadCancel
    moved.issueTimer := Mux(io.deqSel, IssueTimer.Data0.U, IssueTimer.Saturated.U)
    moved.deqPortIdx := Mux(io.deqSel, io.deqPortIdxWrite, 0.U)
    when(io.transEntry.valid) {
      assert(io.transEntry.bits.asUInt === entryUpdate.asUInt, "migration changed the issue state")
    }
  }
  io.enqReady          := !validReg || io.transSel
  io.cancelBypass      := validReg && anyLoadCancel
  io.isFirstIssue      := !status.hasIssued
}
