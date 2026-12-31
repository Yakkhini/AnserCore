// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* IssueQueue top level (design section 5.2). Entries contains EnqEntry and ComplexEntry pools with per-port
 * FU/writeback busy tables, per-pool age matrices and per-dequeue MultiWakeupQueues. No SimpleEntry is used.
 * LSU load wakes arrive through MemScheduler. Immediate integer wakes reuse the registered dequeue.
 * Positive latencies use the registered wakeup pipeline.
 */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles.{IssueQueueParams => _, _}
import ansercore.backend.rename.RenameRedirect

class IssueQueue(
  val params: BundleParams = BundleParams(),
  val iq:     IssueQueueParams,
  earlyFlush: Boolean      = false,
) extends Module {
  iq.validate(params)
  val io        = IO(new IssueQueueIO(params, iq))
  val nextFlush = Option.when(earlyFlush)(IO(Input(Valid(new RenameRedirect(params)))))

  val numEnq     = iq.numEnq
  val numEntries = iq.numEntries
  val numOthers  = iq.numOthers
  val numDeq     = iq.numDeq
  val latWidth   = IssueParams.wbBusyTableWidth

  val entries = Module(new Entries(params, iq))

  // ------------------------------------------------------------------
  // Enqueue conversion from the scheduler request to EntryBundle.
  // ------------------------------------------------------------------
  def makeEntryBundle(uop: ScheduleRequest): EntryBundle = {
    val entry = Wire(new EntryBundle(params, iq))
    entry                   := 0.U.asTypeOf(entry)
    entry.payload.fromDyn(uop)
    entry.imm               := uop.imm
    entry.status.robIdx     := uop.robIdx
    entry.status.fuType     := uop.fuType
    entry.status.issued     := false.B
    entry.status.hasIssued  := false.B
    entry.status.issueTimer := IssueTimer.Saturated.U(IssueTimer.Width.W)
    entry.status.deqPortIdx := 0.U
    for (j <- 0 until iq.numSrc) {
      val srcType = uop.srcType(j)
      val isReg   = SrcType.isRegister(srcType)
      val useRC   = if (params.enableRegCache) uop.useRegCache.get(j) else false.B
      entry.status.srcStatus(j).psrc              := uop.psrc(j)
      entry.status.srcStatus(j).srcType           := srcType
      entry.status.srcStatus(j).srcState          := Mux(
        !isReg || (SrcType.isInteger(srcType) && uop.psrc(j) === 0.U),
        SourceState.Ready.U,
        Mux(LoadShouldCancel(uop.srcLoadDependency(j), io.ldCancel), SourceState.Waiting.U, uop.srcState(j)),
      )
      entry.status.srcStatus(j).dataSources       := MuxCase(
        DataSource.RegisterFile.U(DataSource.Width.W),
        Seq(
          (!isReg)                                            -> DataSource.Immediate.U(DataSource.Width.W),
          (SrcType.isInteger(srcType) && uop.psrc(j) === 0.U) -> DataSource.Zero.U(DataSource.Width.W),
          useRC                                               -> DataSource.RegCache.U(DataSource.Width.W),
        ),
      )
      entry.status.srcStatus(j).srcLoadDependency := VecInit(
        uop.srcLoadDependency(j).map(x => (x << 1)(params.loadDependencyWidth - 1, 0))
      )
      entry.status.srcStatus(j).exuSources        := 0.U
      entry.status.srcStatus(j).regCacheIdx.foreach(_ := uop.regCacheIdx.get(j))
    }
    entry
  }

  val enqNotFlush     = !io.flush.valid
  val enqEntryBundles = Wire(Vec(numEnq, new EntryBundle(params, iq)))
  for (i <- 0 until numEnq) {
    enqEntryBundles(i) := makeEntryBundle(io.enq(i).bits)
    when(io.enq(i).valid) {
      for (s <- 0 until iq.numSrc) {
        val src = io.enq(i).bits.srcType(s)
        if (iq.readsInt && !iq.sourceReadsInt(s)) {
          assert(!SrcType.isInteger(src) || io.enq(i).bits.psrc(s) === 0.U, "integer source has no WB path")
        }
        if (iq.readsFP && !iq.sourceReadsFP(s)) {
          assert(!SrcType.isFloating(src), "floating source has no WB path")
        }
      }
      for (s <- iq.numSrc until params.numSrc) {
        assert(!SrcType.isRegister(io.enq(i).bits.srcType(s)), "trimmed IQ source contains a register")
      }
    }
    io.enq(i).ready    := entries.io.enqEntryEnqReady(i) && enqNotFlush
  }

  // ------------------------------------------------------------------
  // Wakeup inputs include a one-cycle delayed copy for EnqEntry rechecks.
  // ------------------------------------------------------------------
  val wakeUpWBD1    = RegNext(io.wakeUpFromWB, 0.U.asTypeOf(io.wakeUpFromWB))
  val wakeUpIQD1    = RegNext(io.wakeUpFromIQ, 0.U.asTypeOf(io.wakeUpFromIQ))
  val data0CancelD1 = RegNext(io.data0Cancel, 0.U.asTypeOf(io.data0Cancel))

  entries.io.flush               := io.flush
  entries.io.wakeUpFromWB        := io.wakeUpFromWB
  entries.io.wakeUpFromIQ        := io.wakeUpFromIQ
  entries.io.data0Cancel         := io.data0Cancel
  entries.io.ldCancel            := io.ldCancel
  entries.io.history.wb          := wakeUpWBD1
  entries.io.history.iqWakeup    := wakeUpIQD1
  entries.io.history.loadCancel  := RegNext(io.ldCancel, 0.U.asTypeOf(io.ldCancel))
  entries.io.history.data0Cancel := data0CancelD1
  entries.io.data0Resp           := io.data0Resp
  entries.io.data1Resp           := io.data1Resp
  entries.io.memFeedback.foreach(_ := io.memFeedback.get)
  for (i <- 0 until numEnq) {
    entries.io.enq(i).valid := io.enq(i).fire
    entries.io.enq(i).bits  := enqEntryBundles(i)
  }

  // ------------------------------------------------------------------
  // Issue selection.
  // ------------------------------------------------------------------
  val validVec    = VecInit(entries.io.valid.asBools)
  val canIssueVec = VecInit(entries.io.canIssue.asBools)
  val fuTypeVec   = entries.io.fuType
  val enqFireVec  = VecInit((0 until numEnq).map(i => io.enq(i).fire))

  val fuBusyMaskVec  = Wire(Vec(numDeq, UInt(numEntries.W)))
  val intWBMaskVec   = Wire(Vec(numDeq, UInt(numEntries.W)))
  val fpWBMaskVec    = Wire(Vec(numDeq, UInt(numEntries.W)))
  val deqCanIssueVec = Wire(Vec(numDeq, UInt(numEntries.W)))

  val deqBeforeDly = Wire(
    MixedVec(
      iq.exus.map(e =>
        Valid(
          new IssueQueueIssueBundle(
            iq.issueBundleParams,
            ExecutionUnitParams(numRegSrc = params.numSrc),
            params,
            e.issueTransportShape,
          )
        )
      )
    )
  )

  // Reserve only a live winner. Prepare the latency mask for each entry
  // while the age matrix picks one, so the reservation need not wait for
  // the payload mux or its FU decoder.
  private def makeBusyTableWrite(
    latencies: Map[Int, Int],
    deqPort:   Int,
    enabled:   UInt,
    deqValid:  Bool,
  ): FUBusyTableWrite = {
    val write   = Module(new FUBusyTableWrite(latencies, latWidth))
    val mask    = enabled & ~entries.io.cancelled
    val grant   = entries.io.deqSelOH(deqPort).bits
    val columns = latencies.toSeq.groupBy(_._2)
    val slots   = VecInit((0 until latWidth).map { i =>
      val types                   = columns.getOrElse(i, Seq.empty).map(_._1)
      def matches(fu: UInt): Bool = types.map(t => fu === t.U).foldLeft(false.B)(_ || _)
      val eligible                = VecInit(fuTypeVec.map(matches)).asUInt & mask
      val hit                     = (grant & eligible).orR
      assert(
        hit === (deqValid && matches(deqBeforeDly(deqPort).bits.common.fuType)),
        "reservation disagrees with selected FU",
      )
      hit
    })
    write.io.reserve := slots.asUInt
    write.io.data0Resp := io.data0Resp(deqPort)
    write.io.data1Resp := io.data1Resp(deqPort)
    write
  }

  /** Each call creates an independent read side; FU uses local occupancy and WB uses central occupancy. */
  private def makeBusyMask(latencies: Map[Int, Int], busyTable: UInt): UInt = {
    val read = Module(new FUBusyTableRead(latencies, numEntries, latWidth))
    read.io.fuBusyTable := busyTable
    read.io.fuTypeVec   := fuTypeVec
    read.io.mask
  }

  for (d <- 0 until numDeq) {
    val exu = iq.exus(d)

    // ---- FuBusyTable ----
    val needFUBusy = exu.fuLatencyMap.values.toSet.size > 1
    if (needFUBusy) {
      val write = makeBusyTableWrite(exu.fuLatencyMap, d, Fill(numEntries, true.B), deqBeforeDly(d).valid)
      fuBusyMaskVec(d) := makeBusyMask(exu.fuLatencyMap, write.io.busyTable)
    } else {
      fuBusyMaskVec(d) := 0.U
    }

    // ---- Integer writeback reservations ----
    // EXUs may share writeback ports, so even single-latency EXUs must emit reservation vectors.
    // The central busy table merges them for cross-cycle conflicts; data0 arbitrates same-cycle candidates.
    val intWBTableEn = exu.writesInt && exu.intWBLatencyMap.nonEmpty
    val intTable     = Wire(UInt(latWidth.W))
    if (intWBTableEn) {
      val write = makeBusyTableWrite(
        exu.intWBLatencyMap,
        d,
        entries.io.intWrites,
        deqBeforeDly(d).valid && deqBeforeDly(d).bits.common.intWen,
      )
      intTable        := write.io.busyTable
      intWBMaskVec(d) := makeBusyMask(exu.intWBLatencyMap, io.wbBusyTableRead(d).intWBBusyTable)
    } else {
      intTable        := 0.U
      intWBMaskVec(d) := 0.U
    }

    // ---- Floating-point writeback reservations ----
    val fpWBTableEn = exu.writesFP && exu.fpWBLatencyMap.nonEmpty
    val fpTable     = Wire(UInt(latWidth.W))
    if (fpWBTableEn) {
      val write = makeBusyTableWrite(
        exu.fpWBLatencyMap,
        d,
        entries.io.fpWrites,
        deqBeforeDly(d).valid && deqBeforeDly(d).bits.common.fpWen,
      )
      fpTable        := write.io.busyTable
      fpWBMaskVec(d) := makeBusyMask(exu.fpWBLatencyMap, io.wbBusyTableRead(d).fpWBBusyTable)
    } else {
      fpTable        := 0.U
      fpWBMaskVec(d) := 0.U
    }

    io.wbBusyTableWrite(d).intWBBusyTable := intTable
    io.wbBusyTableWrite(d).fpWBBusyTable  := fpTable

    // Combine busy-table masks and port fuType filtering.
    val acceptVec   = VecInit((0 until numEntries).map(e => iq.portAccepts(d, fuTypeVec(e))))
    // An uncertain busy slot masks only the same FU; a busy DIV must not block MUL on the same exit.
    val exuBusyMask = VecInit(fuTypeVec.map(t => (t & io.exuBusy(d)).orR)).asUInt
    deqCanIssueVec(d) := canIssueVec.asUInt & (~fuBusyMaskVec(d)).asUInt &
      (~intWBMaskVec(d)).asUInt & (~fpWBMaskVec(d)).asUInt &
      (~exuBusyMask).asUInt & acceptVec.asUInt
  }

  // Age selection.
  // Enqueue port i always writes EnqEntry i; the age matrix needs the one-hot identity of allocated entries.
  val enqAgeEnq = VecInit((0 until numEnq).map { i =>
    Mux(enqFireVec(i), UIntToOH(i.U, numEnq), 0.U(numEnq.W))
  })

  // Each entry pool owns one age matrix whose updates depend only on enqueue/transfer events.
  // Per-exit differences are expressed by canIssue vectors, including portAccepts FU filtering.
  // Sharing relies on disjoint exit candidates, enforced by IssueParams FU-set requirements.
  // If deqFuSame is added, the second exit must exclude the first exit's selection, as in XiangShan subDeqRequest.
  val enqOldestAll    = AgeDetector(
    numEnq,
    enqAgeEnq,
    VecInit((0 until numDeq).map(d => deqCanIssueVec(d)(numEnq - 1, 0))),
  )
  val othersOldestAll = AgeDetector(
    numOthers,
    entries.io.othersEntryEnqSelVec,
    VecInit((0 until numDeq).map(d => deqCanIssueVec(d)(numEntries - 1, numEnq))),
  )

  for (d <- 0 until numDeq) {
    val enqOldest    = enqOldestAll(d)
    val othersOldest = othersOldestAll(d)

    val selValid = othersOldest.valid || enqOldest.valid
    val selOH    = Cat(othersOldest.bits, Fill(numEnq, !othersOldest.valid) & enqOldest.bits)
    entries.io.deqSelOH(d).valid := selValid
    entries.io.deqSelOH(d).bits  := selOH
  }

  // ------------------------------------------------------------------
  // Dequeue bundle.
  // ------------------------------------------------------------------
  // Only precompute the next Data0 filter. Issue, reservation and the
  // current flush still operate on the original cycle and selected entry.
  val nextKills    = nextFlush.map { r =>
    val check = WireInit(r)
    check.valid := true.B
    VecInit(entries.io.tags.map(t => IssueUtils.flushByIndex(t, check))).asUInt
  }
  val killSelected = nextKills.map { mask =>
    VecInit(entries.io.deqSelOH.map(sel => nextFlush.get.valid && (sel.bits & mask).orR))
  }
  val deqDlyValid  = RegInit(VecInit(Seq.fill(numDeq)(false.B)))
  val deqDlyBits   = Reg(
    MixedVec(
      iq.exus.map(e =>
        new IssueQueueIssueBundle(
          iq.issueBundleParams,
          ExecutionUnitParams(numRegSrc = params.numSrc),
          params,
          e.issueTransportShape,
        )
      )
    )
  )

  for (d <- 0 until numDeq) {
    val entry = entries.io.deqEntry(d)
    val live  = entries.io.deqSelOH(d).bits & ~entries.io.cancelled

    val cancelled = (entries.io.deqSelOH(d).bits & entries.io.cancelled).orR
    deqBeforeDly(d).valid := entry.valid && !cancelled
    assert(deqBeforeDly(d).valid === live.orR, "selected issue disagrees with cancellation")
    deqBeforeDly(d).bits  := 0.U.asTypeOf(deqBeforeDly(d).bits)

    val payload = entry.bits.payload

    for (s <- 0 until params.numSrc) {
      deqBeforeDly(d).bits.srcType(s)            := SrcType.None.U
      deqBeforeDly(d).bits.common.dataSources(s) := DataSource.Zero.U
    }
    for (s <- 0 until iq.numSrc) {
      deqBeforeDly(d).bits.srcType(s)            := entry.bits.srcType(s)
      deqBeforeDly(d).bits.psrc(s)               := entry.bits.psrc(s)
      deqBeforeDly(d).bits.regCacheIdx.foreach(_(s) := entry.bits.regCacheIdx.get(s))
      deqBeforeDly(d).bits.common.dataSources(s) := entry.bits.dataSources(s)
      deqBeforeDly(d).bits.common.exuSources(s)  := entry.bits.exuSources(s)
    }
    io.hints(d).forwardMask      := RegEnable(entry.bits.forwardMask, entry.valid)
    io.hints(d).sameOwner        := false.B
    deqBeforeDly(d).bits.immType := payload.immType

    val common = deqBeforeDly(d).bits.common
    common.fuType          := entry.bits.fuType
    common.fuOpType        := payload.fuOpType
    common.raw.foreach(_ := payload.instr)
    common.usesPC.foreach(_ := payload.usesPCField.getOrElse(payload.instr(6, 0) === "h17".U))
    common.rm.foreach(_ := payload.instr(14, 12))
    common.aqrl.foreach(_ := payload.instr(26, 25))
    common.imm             := entry.bits.imm
    common.isRVCField.foreach(_ := payload.instIsRVC)
    common.robIdx          := entry.bits.robIdx
    common.robUopIdx       := payload.robUopIdx
    common.pdest           := payload.pdest
    common.intWen          := payload.intWen
    common.fpWen           := payload.fpWen
    common.commitSelfFlush := payload.commitSelfFlush
    common.anchor.foreach { a =>
      a.ftqPtr    := payload.ftqPtr
      a.ftqOffset := payload.ftqOffset
    }
    common.lqIndex.foreach(_ := payload.lqIdx)
    common.sqIndex.foreach(_ := payload.sqIdx)
    common.loadDependency  := entry.bits.loadDependency

    deqDlyValid(d) := deqBeforeDly(d).valid
    when(entry.valid) {
      deqDlyBits(d) := deqBeforeDly(d).bits
    }

    val kill      = IssueUtils.flushByIndex(deqDlyBits(d).common.robIdx, io.flush)
    val filter    = killSelected
      .map { denied =>
        val predicted = RegNext(denied(d), false.B)
        when(deqDlyValid(d))(assert(predicted === kill, "Data0 redirect filter changed"))
        predicted
      }
      .getOrElse(kill)
    val surviving = deqDlyValid(d) && !filter
    io.deq(d)
      .valid       := killSelected.map(denied => RegNext(deqBeforeDly(d).valid && !denied(d), false.B)).getOrElse(surviving)
    assert(io.deq(d).valid === surviving, "Data0 validity did not follow issue")
    io.deq(d).bits := deqDlyBits(d)
    if (params.enableReadRetryPriority) {
      // Match against the most recent valid request on this port before
      // the age mux. An idle or redirected beat does not replace the tag.
      val data0    = deqDlyBits(d).common
      val tag      = Cat(data0.robIdx, data0.robUopIdx)
      val previous = RegEnable(tag, io.deq(d).valid)
      val owner    = Mux(io.deq(d).valid, tag, previous)
      val same     = VecInit(entries.io.tags.zip(entries.io.uopTags).map { case (rob, uop) =>
        Cat(rob, uop) === owner
      })
      io.hints(d).sameOwner := RegNext((same.asUInt & entries.io.deqSelOH(d).bits).orR, false.B)
    }
    when(deqDlyValid(d) && !io.deq(d).ready) {
      assert(false.B, "IQ dequeue is expected to be accepted by DataPath every cycle")
    }
  }

  // ------------------------------------------------------------------
  // Speculative wakeup.
  // ------------------------------------------------------------------
  for (d <- 0 until numDeq) {
    val exu = iq.exus(d)
    if (exu.hasIssueWakeup && exu.wakeupFULatencySet == Set(0) && !exu.isFPExeUnit) {
      // A fixed, immediate producer has exactly the Data0 lifetime. The
      // issue register already contains its payload and redirect filter.
      val request = io.deq(d)
      val out     = io.wakeupToIQ(d)
      out.valid               := request.valid
      out.bits.robIdx         := request.bits.common.robIdx
      out.bits.pdest          := request.bits.common.pdest
      out.bits.intWen         := request.bits.common.intWen
      out.bits.fpWen          := request.bits.common.fpWen
      out.bits.loadDependency := request.bits.common.loadDependency
      out.bits.is0Lat         := true.B
      when(request.valid)(assert(exu.isFixedFU(request.bits.common.fuType), "unexpected immediate producer"))
    } else if (exu.hasIssueWakeup) {
      // Reuse the Data0 register. A latency-one producer is checked
      // for Data0 failure immediately and broadcasts at the next edge.
      val fromData0 = !exu.wakeupFULatencySet.contains(0)
      val valid     = if (fromData0) io.deq(d).valid else deqBeforeDly(d).valid
      val producer  = if (fromData0) io.deq(d).bits.common else deqBeforeDly(d).bits.common
      val eligible  = valid && !(exu.isFPExeUnit.B && producer.intWen)
      val latencies = exu.wakeupFULatencySet.toSeq.sorted
      val latencyOH = VecInit(latencies.map { lat =>
        val matching = exu.fuLatencyMap.collect { case (fu, delay) if delay == lat => fu }.toSeq
        eligible && matching.map(fu => producer.fuType === fu.U).reduce(_ || _)
      }).asUInt
      val hasLat    = latencyOH.orR
      val lat       = Mux1H(latencyOH, latencies.map(_.U))
      assert(PopCount(latencyOH) <= 1.U, "multiple predicted latencies for one issue")
      val wq        = Module(
        new MultiWakeupQueue(exu.wakeupFULatencySet, params, fromData0 = fromData0, earlyFlush = earlyFlush)
      )
      wq.nextFlush.foreach(_ := nextFlush.get)
      wq.killSelected.foreach(_ := killSelected.get(d))
      val flush     = Wire(new WakeupFlush(params))
      flush.redirect                    := io.flush
      flush.ldCancel                    := io.ldCancel
      flush.data0Fail                   := io.data0Resp(d).valid && IssueRespType.isBlocked(io.data0Resp(d).bits.resp)
      flush.data1Fail                   := io.data1Resp(d).valid && IssueRespType.isBlocked(io.data1Resp(d).bits.resp)
      // data1Fail revokes speculative wakeup inside WakeupQueue and is the sole source of consumer data1 cancellation.
      // No additional data1Cancel broadcast to IQ is needed.
      // FEX F2I integer results use actual writeback only, without speculative integer-IQ wakeup.
      // FEX results writing FP PRF (fpWen) still enter WakeupQueue and wake FP IQs.
      wq.io.flush                       := flush
      wq.io.enq.valid                   := hasLat
      wq.io.enq.bits.lat                := lat
      wq.io.enq.bits.latencyOH.foreach(_ := latencyOH)
      wq.io.enq.bits.uop.robIdx         := producer.robIdx
      wq.io.enq.bits.uop.intWen         := producer.intWen
      wq.io.enq.bits.uop.fpWen          := producer.fpWen
      wq.io.enq.bits.uop.pdest          := producer.pdest
      wq.io.enq.bits.uop.loadDependency := producer.loadDependency
      wq.io.enq.bits.uop.is0Lat         := lat === 0.U

      io.wakeupToIQ(d).valid := wq.io.deq.valid
      io.wakeupToIQ(d).bits  := wq.io.deq.bits
    } else {
      io.wakeupToIQ(d).valid := false.B
      io.wakeupToIQ(d).bits  := 0.U.asTypeOf(io.wakeupToIQ(d).bits)
    }
  }

  // ------------------------------------------------------------------
  // Status.
  // ------------------------------------------------------------------
  io.status.validCnt := PopCount(validVec)

  for (d <- 0 until numDeq) {
    io.validCntDeqVec(d) := PopCount((0 until numEntries).map { e =>
      validVec(e) && iq.portAccepts(d, fuTypeVec(e))
    })
  }
  io.perf := 0.U.asTypeOf(io.perf)
  if (params.enableIssuePerf) {
    def countEvents(event: UInt): UInt = {
      val count = RegInit(0.U(32.W))
      when(event =/= 0.U)(count := count + event)
      count
    }
    for (n <- 0 to numEntries) io.perf.occupancy(n) := countEvents((PopCount(validVec) === n.U).asUInt)
    io.perf.readyCount := countEvents(PopCount(canIssueVec))
    io.perf.attempts   := countEvents(PopCount(deqBeforeDly.map(_.valid)))
    io.perf.retries    := countEvents(PopCount(deqBeforeDly.zipWithIndex.map { case (d, i) =>
      d.valid && !entries.io.deqEntry(i).bits.isFirstIssue
    }))

  }
}
