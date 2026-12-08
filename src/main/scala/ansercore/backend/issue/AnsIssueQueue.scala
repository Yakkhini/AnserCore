/* IssueQueue top level (design section 5.2). Entries contains EnqEntry and ComplexEntry pools with per-port
 * FU/writeback busy tables, per-pool age matrices and per-dequeue MultiWakeupQueues. No SimpleEntry is used.
 * Uncertain arithmetic wakes through WB; LSU load wakes arrive through MemScheduler. Fixed WakeupQueue outputs
 * are registered once to break IQ combinational loops.
 */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.rename.AnsRenameRedirect

class AnsIssueQueue(
  val params: BundleParams = BundleParams(),
  val iq:     AnsIssueQueueParams,
) extends Module {
  iq.validate(params)
  val io = IO(new AnsIssueQueueIO(params, iq))

  val numEnq     = iq.numEnq
  val numEntries = iq.numEntries
  val numOthers  = iq.numOthers
  val numDeq     = iq.numDeq
  val latWidth   = AnsIssueParams.wbBusyTableWidth

  val entries = Module(new AnsEntries(params, iq))

  // ------------------------------------------------------------------
  // Enqueue conversion from the scheduler request to EntryBundle.
  // ------------------------------------------------------------------
  def makeEntryBundle(uop: AnsScheduleRequest): AnsEntryBundle = {
    val entry = Wire(new AnsEntryBundle(params, iq))
    entry                   := 0.U.asTypeOf(entry)
    entry.payload.fromDyn(uop)
    entry.imm               := uop.imm
    entry.status.robIdx     := uop.robIdx
    entry.status.fuType     := uop.fuType
    entry.status.issued     := false.B
    entry.status.hasIssued  := false.B
    entry.status.issueTimer := AnsIssueTimer.saturated.U(AnsIssueTimer.width.W)
    entry.status.deqPortIdx := 0.U
    for (j <- 0 until iq.numSrc) {
      val srcType = uop.srcType(j)
      val isReg   = SrcType.isRegister(srcType)
      val useRc   = if (params.enableRegCache) uop.useRegCache.get(j) else false.B
      entry.status.srcStatus(j).psrc              := uop.psrc(j)
      entry.status.srcStatus(j).srcType           := srcType
      entry.status.srcStatus(j).srcState          := Mux(
        !isReg || (SrcType.isInteger(srcType) && uop.psrc(j) === 0.U),
        SourceState.ready.U,
        Mux(LoadShouldCancel(uop.srcLoadDependency(j), io.ldCancel), SourceState.waiting.U, uop.srcState(j)),
      )
      entry.status.srcStatus(j).dataSources       := MuxCase(
        DataSource.registerFile.U(DataSource.width.W),
        Seq(
          (!isReg)                                            -> DataSource.immediate.U(DataSource.width.W),
          (SrcType.isInteger(srcType) && uop.psrc(j) === 0.U) -> DataSource.zero.U(DataSource.width.W),
          useRc                                               -> DataSource.regCache.U(DataSource.width.W),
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
  val enqEntryBundles = Wire(Vec(numEnq, new AnsEntryBundle(params, iq)))
  for (i <- 0 until numEnq) {
    enqEntryBundles(i) := makeEntryBundle(io.enq(i).bits)
    when(io.enq(i).valid) {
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
  val intWbMaskVec   = Wire(Vec(numDeq, UInt(numEntries.W)))
  val fpWbMaskVec    = Wire(Vec(numDeq, UInt(numEntries.W)))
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

  /** Each call creates an independent write side; FU/WB callers supply reservation enables. */
  private def makeBusyTableWrite(latencies: Map[Int, Int], deqPort: Int, deqValid: Bool): AnsFuBusyTableWrite = {
    val write = Module(new AnsFuBusyTableWrite(latencies, latWidth))
    write.io.deqValid  := deqValid
    write.io.deqFuType := deqBeforeDly(deqPort).bits.common.fuType
    write.io.data0Resp := io.data0Resp(deqPort)
    write.io.data1Resp := io.data1Resp(deqPort)
    write
  }

  /** Each call creates an independent read side; FU uses local occupancy and WB uses central occupancy. */
  private def makeBusyMask(latencies: Map[Int, Int], busyTable: UInt): UInt = {
    val read = Module(new AnsFuBusyTableRead(latencies, numEntries, latWidth))
    read.io.fuBusyTable := busyTable
    read.io.fuTypeVec   := fuTypeVec
    read.io.mask
  }

  for (d <- 0 until numDeq) {
    val exu = iq.exus(d)

    // ---- FuBusyTable ----
    val needFuBusy = exu.fuLatencyMap.values.toSet.size > 1
    if (needFuBusy) {
      val write = makeBusyTableWrite(exu.fuLatencyMap, d, deqBeforeDly(d).valid)
      fuBusyMaskVec(d) := makeBusyMask(exu.fuLatencyMap, write.io.busyTable)
    } else {
      fuBusyMaskVec(d) := 0.U
    }

    // ---- WbFuBusyTable：int ----
    // EXUs may share writeback ports, so even single-latency EXUs must emit reservation vectors.
    // The central busy table merges them for cross-cycle conflicts; data0 arbitrates same-cycle candidates.
    val intWbTableEn = exu.writesInt && exu.intWbLatencyMap.nonEmpty
    val intTable     = Wire(UInt(latWidth.W))
    if (intWbTableEn) {
      val write = makeBusyTableWrite(
        exu.intWbLatencyMap,
        d,
        deqBeforeDly(d).valid && deqBeforeDly(d).bits.common.intWen,
      )
      intTable        := write.io.busyTable
      intWbMaskVec(d) := makeBusyMask(exu.intWbLatencyMap, io.wbBusyTableRead(d).intWbBusyTable)
    } else {
      intTable        := 0.U
      intWbMaskVec(d) := 0.U
    }

    // ---- WbFuBusyTable：fp ----
    val fpWbTableEn = exu.writesFp && exu.fpWbLatencyMap.nonEmpty
    val fpTable     = Wire(UInt(latWidth.W))
    if (fpWbTableEn) {
      val write = makeBusyTableWrite(
        exu.fpWbLatencyMap,
        d,
        deqBeforeDly(d).valid && deqBeforeDly(d).bits.common.fpWen,
      )
      fpTable        := write.io.busyTable
      fpWbMaskVec(d) := makeBusyMask(exu.fpWbLatencyMap, io.wbBusyTableRead(d).fpWbBusyTable)
    } else {
      fpTable        := 0.U
      fpWbMaskVec(d) := 0.U
    }

    io.wbBusyTableWrite(d).intWbBusyTable := intTable
    io.wbBusyTableWrite(d).fpWbBusyTable  := fpTable

    // Combine busy-table masks and port fuType filtering.
    val acceptVec   = VecInit((0 until numEntries).map(e => iq.portAccepts(d, fuTypeVec(e))))
    // An uncertain busy slot masks only the same FU; a busy DIV must not block MUL on the same exit.
    val exuBusyMask = VecInit(fuTypeVec.map(t => (t & io.exuBusy(d)).orR)).asUInt
    deqCanIssueVec(d) := canIssueVec.asUInt & (~fuBusyMaskVec(d)).asUInt &
      (~intWbMaskVec(d)).asUInt & (~fpWbMaskVec(d)).asUInt &
      (~exuBusyMask).asUInt & acceptVec.asUInt
  }

  // Age selection.
  // Enqueue port i always writes EnqEntry i; the age matrix needs the one-hot identity of allocated entries.
  val enqAgeEnq = VecInit((0 until numEnq).map { i =>
    Mux(enqFireVec(i), UIntToOH(i.U, numEnq), 0.U(numEnq.W))
  })

  // Each entry pool owns one age matrix whose updates depend only on enqueue/transfer events.
  // Per-exit differences are expressed by canIssue vectors, including portAccepts FU filtering.
  // Sharing relies on disjoint exit candidates, enforced by AnsIssueParams FU-set requirements.
  // If deqFuSame is added, the second exit must exclude the first exit's selection, as in XiangShan subDeqRequest.
  val enqOldestAll    = AnsAgeDetector(
    numEnq,
    enqAgeEnq,
    VecInit((0 until numDeq).map(d => deqCanIssueVec(d)(numEnq - 1, 0))),
  )
  val othersOldestAll = AnsAgeDetector(
    numOthers,
    entries.io.othersEntryEnqSelVec,
    VecInit((0 until numDeq).map(d => deqCanIssueVec(d)(numEntries - 1, numEnq))),
  )

  for (d <- 0 until numDeq) {
    val enqOldest    = enqOldestAll(d)
    val othersOldest = othersOldestAll(d)

    entries.io.enqEntryOldestSel(d)    := enqOldest
    entries.io.othersEntryOldestSel(d) := othersOldest
    val selValid = othersOldest.valid || enqOldest.valid
    val selOH    = Cat(othersOldest.bits, Fill(numEnq, !othersOldest.valid) & enqOldest.bits)
    entries.io.deqSelOH(d).valid := selValid
    entries.io.deqSelOH(d).bits  := selOH
    entries.io.deqReady(d)       := true.B
  }

  // ------------------------------------------------------------------
  // Dequeue bundle.
  // ------------------------------------------------------------------
  val deqDlyValid = RegInit(VecInit(Seq.fill(numDeq)(false.B)))
  val deqDlyBits  = Reg(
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
    val entry     = entries.io.deqEntry(d)
    val selected  = entry.valid
    val cancelled = entry.bits.cancel

    deqBeforeDly(d).valid := selected && !cancelled
    deqBeforeDly(d).bits  := 0.U.asTypeOf(deqBeforeDly(d).bits)

    val payload = entry.bits.payload

    for (s <- 0 until params.numSrc) {
      deqBeforeDly(d).bits.srcType(s)            := SrcType.none.U
      deqBeforeDly(d).bits.common.dataSources(s) := DataSource.zero.U
    }
    for (s <- 0 until iq.numSrc) {
      deqBeforeDly(d).bits.srcType(s)            := entry.bits.srcType(s)
      deqBeforeDly(d).bits.psrc(s)               := entry.bits.psrc(s)
      deqBeforeDly(d).bits.regCacheIdx.foreach(_(s) := entry.bits.regCacheIdx.get(s))
      deqBeforeDly(d).bits.common.dataSources(s) := entry.bits.dataSources(s)
      deqBeforeDly(d).bits.common.exuSources(s)  := entry.bits.exuSources(s)
    }
    deqBeforeDly(d).bits.immType := payload.immType

    val common = deqBeforeDly(d).bits.common
    common.fuType          := entry.bits.fuType
    common.fuOpType        := payload.fuOpType
    common.raw.foreach(_ := payload.instr)
    common.usesPc.foreach(_ := payload.usesPcField.getOrElse(payload.instr(6, 0) === "h17".U))
    common.rm.foreach(_ := payload.instr(14, 12))
    common.aqrl.foreach(_ := payload.instr(26, 25))
    common.imm             := entry.bits.imm
    common.isRvcField.foreach(_ := payload.instIsRvc)
    common.robIdx          := entry.bits.robIdx
    common.robUopIdx       := payload.robUopIdx
    common.pdest           := payload.pdest
    common.intWen          := payload.intWen
    common.fpWen           := payload.fpWen
    common.commitSelfFlush := payload.commitSelfFlush
    common.anchor.foreach { a => a.ftqPtr := payload.ftqPtr; a.ftqOffset := payload.ftqOffset }
    common.lqIndex.foreach(_ := payload.lqIdx)
    common.sqIndex.foreach(_ := payload.sqIdx)
    common.loadDependency  := entry.bits.loadDependency

    deqDlyValid(d) := deqBeforeDly(d).valid
    when(deqBeforeDly(d).valid) {
      deqDlyBits(d) := deqBeforeDly(d).bits
    }

    io.deq(d).valid := deqDlyValid(d) && !AnsIssueUtils.needFlush(deqDlyBits(d).common.robIdx, io.flush)
    io.deq(d).bits  := deqDlyBits(d)
    when(deqDlyValid(d) && !io.deq(d).ready) {
      assert(false.B, "IQ dequeue is expected to be accepted by DataPath every cycle")
    }
  }

  // ------------------------------------------------------------------
  // Speculative wakeup.
  // ------------------------------------------------------------------
  for (d <- 0 until numDeq) {
    val exu = iq.exus(d)
    if (exu.hasIssueWakeup) {
      val latPairs = exu.fuLatencyMap.toSeq
      val latSel   = latPairs.map { case (fu, lat) => (deqBeforeDly(d).bits.common.fuType === fu.U, lat.U) }
      val hasLat   = VecInit(latSel.map(_._1)).asUInt.orR
      val lat      = Mux1H(latSel)

      val wq    = Module(new AnsMultiWakeupQueue(exu.wakeupFuLatencySet, params))
      val flush = Wire(new AnsWakeupFlush(params))
      flush.redirect  := io.flush
      flush.ldCancel  := io.ldCancel
      flush.data0Fail := io.data0Resp(d).valid && IssueRespType.isBlocked(io.data0Resp(d).bits.resp)
      flush.data1Fail := io.data1Resp(d).valid && IssueRespType.isBlocked(io.data1Resp(d).bits.resp)
      // data1Fail revokes speculative wakeup inside WakeupQueue and is the sole source of consumer data1 cancellation.
      // No additional data1Cancel broadcast to IQ is needed.
      // FEX F2I integer results use actual writeback only, without speculative integer-IQ wakeup.
      // FEX results writing FP PRF (fpWen) still enter WakeupQueue and wake FP IQs.
      val iqWakeupEligible = !(exu.isFpExeUnit.B && deqBeforeDly(d).bits.common.intWen)
      wq.io.flush                       := flush
      wq.io.enq.valid                   := deqBeforeDly(d).valid && hasLat && iqWakeupEligible
      wq.io.enq.bits.lat                := lat
      wq.io.enq.bits.uop.robIdx         := deqBeforeDly(d).bits.common.robIdx
      wq.io.enq.bits.uop.intWen         := deqBeforeDly(d).bits.common.intWen
      wq.io.enq.bits.uop.fpWen          := deqBeforeDly(d).bits.common.fpWen
      wq.io.enq.bits.uop.pdest          := deqBeforeDly(d).bits.common.pdest
      wq.io.enq.bits.uop.loadDependency := deqBeforeDly(d).bits.common.loadDependency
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
