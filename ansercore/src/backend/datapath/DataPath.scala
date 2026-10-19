// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* DataPath owns data0/data1 between IssueQueue and BypassNetwork. data0 arbitrates PRF reads, checks same-cycle
 * writeback conflicts and queries PC/targets; data1 registers control and PRF/RegCache data and produces
 * responses/cancellation. BypassNetwork selects final operands. PRF, RegCache and the central WbFuBusyTable live
 * here; the FTQ service manages PC storage over ROB lifetimes. PRF uses address banks and data splits, 4x4 by
 * default.
 */
package ansercore.backend.datapath

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.{IssueParams, IssueUtils}
import ansercore.backend.rename.{RenameParams, RenameRedirect}

class DataPath(
  val params:     BundleParams = BundleParams(),
  val prfConfig:  PrfConfig    = PrfConfig(),
  val predecoded: Boolean      = false,
) extends Module {
  IssueParams.validate(params)
  val io = IO(new DataPathIO(params, predecoded))

  val nExu   = IssueParams.nExu
  val numSrc = params.numSrc

  // ------------------------------------------------------------------
  // PRF address banks and data splits, 4x4 by default.
  // ------------------------------------------------------------------
  val intRf = Module(
    new RegFile(
      RegFileParams(
        numEntries     = RenameParams.intPhyRegs,
        dataWidth      = params.xlen,
        addrWidth      = params.physicalRegWidth,
        numRead        = IssueParams.nIntRd,
        numWrite       = IssueParams.nIntWb,
        numAddrBanks   = prfConfig.intAddrBanks,
        numDataSplits  = prfConfig.intDataSplits,
        hasZero        = true,
        captureBanks   = true,
        predecodeRead  = true,
        predecodeWrite = predecoded && prfConfig.intAddrBanks == RegFileSelection.intBanks,
      )
    )
  )
  val fpRf  = Module(
    new RegFile(
      RegFileParams(
        numEntries    = RenameParams.fpPhyRegs,
        dataWidth     = params.xlen,
        addrWidth     = params.physicalRegWidth,
        numRead       = IssueParams.nFpRd,
        numWrite      = IssueParams.nFpWb,
        numAddrBanks  = prfConfig.fpAddrBanks,
        numDataSplits = prfConfig.fpDataSplits,
        hasZero       = false,
        predecodeRead = true,
      )
    )
  )

  for (k <- 0 until IssueParams.nIntWb) {
    intRf.io.write(k).selection.foreach(_ := io.intSelect.get(k))
    intRf.io.write(k).wen  := io.intWriteBack(k).wen
    intRf.io.write(k).addr := io.intWriteBack(k).addr
    intRf.io.write(k).data := io.intWriteBack(k).data
  }
  for (k <- 0 until IssueParams.nFpWb) {
    fpRf.io.write(k).wen  := io.fpWriteBack(k).wen
    fpRf.io.write(k).addr := io.fpWriteBack(k).addr
    fpRf.io.write(k).data := io.fpWriteBack(k).data
  }

  // ------------------------------------------------------------------
  // Validate cache hints before PRF arbitration so a miss uses the normal read/retry path.
  // ------------------------------------------------------------------
  private val rcReadPorts = nExu * numSrc
  private val regCache    =
    if (params.enableRegCache) Some(Module(new RegCache(params, rcReadPorts, IssueParams.nIntWb))) else None
  if (params.enableRegCache) {
    val rc = regCache.get
    rc.io.flush   := io.flush.valid
    rc.io.alloc   := io.rcAlloc.get
    rc.io.write   := io.intWriteBack
    io.rcFill.get := rc.io.fill
    for {
      e <- 0 until nExu
      s <- 0 until numSrc
    } {
      val in   = io.fromIQ(e)
      val read = rc.io.read(e * numSrc + s)
      read.ren  := in.valid && DataSource.readRegCache(in.bits.common.dataSources(s))
      read.addr := in.bits.regCacheIdx.get(s)
      read.tag  := in.bits.psrc(s)
    }
  }
  private val rcMiss      = VecInit(
    (0 until nExu).map(e =>
      VecInit((0 until numSrc).map { s =>
        if (params.enableRegCache)
          DataSource.readRegCache(io.fromIQ(e).bits.common.dataSources(s)) &&
          !regCache.get.io.read(e * numSrc + s).hit
        else false.B
      })
    )
  )
  private val rcRdata     =
    if (params.enableRegCache) regCache.get.io.read.map(_.data) else Seq.fill(rcReadPorts)(0.U(params.xlen.W))

  val intArb = Module(
    new RFReadArbiter(
      DataPathParams.intRdGroups,
      IssueParams.nIntRd,
      nExu,
      numSrc,
      params.physicalRegWidth,
      Some(intRf.p),
    )
  )
  val fpArb  = Module(
    new RFReadArbiter(
      DataPathParams.fpRdGroups,
      IssueParams.nFpRd,
      nExu,
      numSrc,
      params.physicalRegWidth,
      Some(fpRf.p),
    )
  )

  private val retryPriority =
    if (params.enableReadRetryPriority) Some(Module(new ReadRetryPriority(params, nExu, filtered = predecoded)))
    else None
  private val boostExuOH    = retryPriority.map(_.io.boostExuOH).getOrElse(0.U(nExu.W))
  intArb.io.boostExuOH := boostExuOH
  fpArb.io.boostExuOH  := boostExuOH
  retryPriority.foreach(_.io.flush := io.flush)

  for (e <- 0 until nExu) {
    val exu = IssueParams.exuByIndex(e)
    val in  = io.fromIQ(e)
    for (s <- 0 until numSrc) {
      val intSlot = exu.intRdPorts(s) >= 0
      val fpSlot  = exu.fpRdPorts(s) >= 0
      intArb.io.reqValid(e)(s) := intSlot.B && in.valid &&
        SrcType.isInteger(in.bits.srcType(s)) && (DataSource.readReg(in.bits.common.dataSources(s)) || rcMiss(e)(s))
      intArb.io.reqAddr(e)(s)  := in.bits.psrc(s)
      fpArb.io.reqValid(e)(s)  := fpSlot.B && in.valid &&
        SrcType.isFloating(in.bits.srcType(s)) && (DataSource.readReg(in.bits.common.dataSources(s)) || rcMiss(e)(s))
      fpArb.io.reqAddr(e)(s)   := in.bits.psrc(s)
    }
  }

  val intRfRaddr = intArb.io.portAddr
  val fpRfRaddr  = fpArb.io.portAddr

  for (p <- 0 until IssueParams.nIntRd) {
    intRf.io.read(p).selection.get := intArb.io.selection.get(p)
    intRf.io.read(p).addr          := intRfRaddr(p)
  }
  for (p <- 0 until IssueParams.nFpRd) {
    fpRf.io.read(p).selection.get := fpArb.io.selection.get(p)
    fpRf.io.read(p).addr          := fpRfRaddr(p)
  }

  val intRfRdata = VecInit(intRf.io.read.map(_.data))
  val fpRfRdata  = RegNext(VecInit((0 until IssueParams.nFpRd).map(p => fpRf.io.read(p).data)))

  // ------------------------------------------------------------------
  // Same-cycle writeback-port conflicts.
  // ------------------------------------------------------------------
  val wbCollide = Module(new WBCollideChecker(nExu, IssueParams.nIntWb, IssueParams.nFpWb))
  for (e <- 0 until nExu) {
    wbCollide.io.valid(e)  := io.fromIQ(e).valid
    wbCollide.io.fuType(e) := io.fromIQ(e).bits.common.fuType
    wbCollide.io.intWen(e) := io.fromIQ(e).bits.common.intWen
    wbCollide.io.fpWen(e)  := io.fromIQ(e).bits.common.fpWen
  }

  // ------------------------------------------------------------------
  // PC / target
  // ------------------------------------------------------------------
  val prevFlush   = RegNext(io.flush, 0.U.asTypeOf(io.flush))
  val pcExus      = IssueParams.pcReadExus :+ IssueParams.bjuExu
  val pcPortOfExu = IssueParams.pcReadExus.zipWithIndex.map { case (e, i) => e.exuIdx -> i }.toMap +
    (IssueParams.bjuExu.exuIdx -> 0)
  pcExus.foreach { e =>
    val data0 = io.fromIQ(e.exuIdx)
    val read  = if (e.hasRedirect) io.bjuPcRead else io.pcRead(pcPortOfExu(e.exuIdx))
    read.valid     := data0.valid && !IssueUtils.flushByIndex(data0.bits.common.robIdx, io.flush) &&
      !IssueUtils.flushByIndex(data0.bits.common.robIdx, prevFlush) &&
      (e.hasRedirect.B || data0.bits.common.instr(6, 0) === "b0010111".U)
    read.ftqPtr    := data0.bits.common.ftqPtr
    read.ftqOffset := data0.bits.common.ftqOffset
  }
  io.bjuPcRead.isRvc := io.fromIQ(IssueParams.bjuExu.exuIdx).bits.common.isRvc

  // ------------------------------------------------------------------
  // Central Wb busy table
  // ------------------------------------------------------------------
  val wbBusy = Module(new WbFuBusyTable(params))
  wbBusy.io.write    := io.wbBusyTableWrite
  io.wbBusyTableRead := wbBusy.io.read

  // ------------------------------------------------------------------
  // data0 / data1
  // ------------------------------------------------------------------
  val data1Valid = RegInit(VecInit(Seq.fill(nExu)(false.B)))
  val data1Data  = Reg(MixedVec(io.fromIQ.map(_.bits.cloneType)))

  // Propagate only the previous cycle's fixed latency0 data0 failure; EXU identity must not cancel older results.
  val blocked0Lat   = Wire(Vec(nExu, Bool()))
  val blocked0LatD1 = RegNext(blocked0Lat, 0.U.asTypeOf(blocked0Lat))
  val blockedMask   = VecInit(IssueParams.zeroLatencySources.map(blocked0LatD1(_))).asUInt

  val readFailedVec    = Wire(Vec(nExu, Bool()))
  val forwardCancelVec = Wire(Vec(nExu, Bool()))
  val loadCancelVec    = Wire(Vec(nExu, Bool()))
  val data0BlockVec    = Wire(Vec(nExu, Bool()))
  val intWbOkVec       = Wire(Vec(nExu, Bool()))
  val fpWbOkVec        = Wire(Vec(nExu, Bool()))

  for (e <- 0 until nExu) {
    val exu   = IssueParams.exuByIndex(e)
    val data0 = io.fromIQ(e)

    val srcNotBlock     = !intArb.io.denied(e) && !fpArb.io.denied(e)
    val forwardCanceled = Wire(Vec(numSrc, Bool()))
    for (s <- 0 until numSrc) {
      // Zero-latency cancellation advances along the dependency chain selected each cycle.
      val forwardFromCanceled = DataSource.readForward(data0.bits.common.dataSources(s)) &&
        VecInit((0 until nExu).map { p =>
          data0.bits.common.exuSources(s) === (p + 1).U &&
          blocked0LatD1(p)
        }).asUInt.orR
      forwardCanceled(s) := forwardFromCanceled
    }

    val intWbOk         = !data0.bits.common.intWen || wbCollide.io.intGrant(e)
    val fpWbOk          = !data0.bits.common.fpWen || wbCollide.io.fpGrant(e)
    val data0LoadCancel = LoadShouldCancel(data0.bits.common.loadDependency, io.ldCancel)
    val cancelForward   = if (predecoded) (io.hints.get(e).forwardMask & blockedMask).orR else forwardCanceled.asUInt.orR
    when(data0.valid) {
      assert(cancelForward === forwardCanceled.asUInt.orR, "zero-latency forward mask differs from source identity")
    }
    val notBlock        = srcNotBlock && !cancelForward && intWbOk && fpWbOk && !data0LoadCancel
    intWbOkVec(e) := intWbOk
    fpWbOkVec(e)  := fpWbOk

    val data1EntryFlush = IssueUtils.flushByIndex(data0.bits.common.robIdx, io.flush) ||
      IssueUtils.flushByIndex(data0.bits.common.robIdx, prevFlush)
    val data1OutFlush   = IssueUtils.flushByIndex(data1Data(e).common.robIdx, io.flush) ||
      IssueUtils.flushByIndex(data1Data(e).common.robIdx, prevFlush)

    // data0 sends block only on failure; a pass leaves valid low and the entry advances its timer to data1.
    // Inactive requests always receive a grant. No late validity or source
    // type decode is needed on the read-denial path.
    val data0Blocked = !srcNotBlock || (data0.valid && (cancelForward || !intWbOk || !fpWbOk || data0LoadCancel))
    assert(data0Blocked === (data0.valid && !notBlock), "read denial for an inactive request")
    readFailedVec(e)    := data0.valid && !srcNotBlock
    forwardCancelVec(e) := data0.valid && cancelForward
    loadCancelVec(e)    := data0.valid && data0LoadCancel
    data0BlockVec(e)    := data0Blocked
    retryPriority.foreach { priority =>
      priority.io.sameOwner.foreach(_(e) := io.hints.get(e).sameOwner)
      priority.io.request(e).valid          := data0.valid
      priority.io.request(e).bits.robIdx    := data0.bits.common.robIdx
      priority.io.request(e).bits.robUopIdx := data0.bits.common.robUopIdx
      priority.io.readFailed(e)             := readFailedVec(e)
      priority.io.accepted(e)               := data0.fire && notBlock && !data1EntryFlush
    }
    val isFixed0 = exu.fuLatencyMap
      .filter(_._2 == 0)
      .keys
      .map(fu => data0.bits.common.fuType === fu.U)
      .foldLeft(false.B)(_ || _)
    blocked0Lat(e)      := data0Blocked && isFixed0

    io.toIq.data0Resp(e).valid         := data0Blocked
    io.toIq.data0Resp(e).bits.resp     := IssueRespType.block.U
    io.toIq.data0Resp(e).bits.fuType   := data0.bits.common.fuType
    io.toIq.data0Cancel(e)             := data0Blocked
    io.data0CancelToDispatch(e).intWen := data0Blocked && data0.bits.common.intWen
    io.data0CancelToDispatch(e).fpWen  := data0Blocked && data0.bits.common.fpWen
    io.data0CancelToDispatch(e).pdest  := data0.bits.common.pdest

    // Acceptance consumes this attempt; responses request retries instead of holding work in data0/data1.
    data0.ready := true.B

    data1Valid(e) := data0.fire && notBlock && !data1EntryFlush
    when(data0.fire && notBlock && !data1EntryFlush) {
      data1Data(e)                       := data0.bits
      for (s <- 0 until numSrc) {
        when(rcMiss(e)(s))(data1Data(e).common.dataSources(s) := DataSource.registerFile.U)
      }
      data1Data(e).common.loadDependency := IssueUtils.shiftLoadDependency(data0.bits.common.loadDependency)
    }

    val data1LoadCancel = LoadShouldCancel(data1Data(e).common.loadDependency, io.ldCancel)
    // Fixed-latency FUs must accept data1 on schedule; only load cancellation can invalidate data1.
    // Waking loadDependency, WakeupQueue data1Fail and IQ cancelBypass already cover that cancellation.
    // No additional data1Cancel broadcast to IQ is needed.
    when(data1Valid(e) && !data1OutFlush && !data1LoadCancel && exu.isFixedFu(data1Data(e).common.fuType)) {
      assert(io.toBypassNetwork(e).ready, "fixed data1 must be accepted after data0")
    }
    val data1Resp       = Wire(new IssueEntryResponse(params))
    data1Resp.resp   := Mux(
      data1OutFlush,
      IssueRespType.success.U,
      Mux(
        io.toBypassNetwork(e).ready && !data1LoadCancel,
        if (exu.needsMemFeedback) IssueRespType.uncertain.U else IssueRespType.success.U,
        IssueRespType.block.U,
      ),
    )
    data1Resp.fuType := data1Data(e).common.fuType

    io.toIq.data1Resp(e).valid := data1Valid(e)
    io.toIq.data1Resp(e).bits  := data1Resp
    // data1 fills PRF data and control; BypassNetwork selects the final operands.
    val exuIn = data1Data(e).full

    for (s <- 0 until numSrc) {
      val srcType = data1Data(e).srcType(s)
      val intPort = exu.intRdPorts(s)
      val fpPort  = exu.fpRdPorts(s)
      val intSel  = if (intPort >= 0) SrcType.isInteger(srcType) else false.B
      val fpSel   = if (fpPort >= 0) SrcType.isFloating(srcType) else false.B
      val intData = if (intPort >= 0) intRfRdata(intPort) else 0.U(params.xlen.W)
      val fpData  = if (fpPort >= 0) fpRfRdata(fpPort) else 0.U(params.xlen.W)
      exuIn.src(s) := Mux(intSel, intData, Mux(fpSel, fpData, 0.U(params.xlen.W)))
    }

    if (pcPortOfExu.contains(e)) {
      val port = pcPortOfExu(e)
      if (exu.needPc) {
        exuIn.pc            := io.bjuPcRead.pc
        exuIn.predictValid  := true.B
        exuIn.predictTaken  := io.bjuPcRead.predictedTaken
        exuIn.predictTarget := io.bjuPcRead.predictedNext
      } else exuIn.pc := io.pcRead(port).pc
    }

    io.toBypassNetwork(e).valid := data1Valid(e) && !data1OutFlush && !data1LoadCancel
    io.toBypassNetwork(e).bits  := exuIn

    for (s <- 0 until numSrc) {
      io.rcData.foreach(_(e)(s) := rcRdata(e * numSrc + s))
    }
  }

  // ------------------------------------------------------------------
  // Read-only performance counters.
  // ------------------------------------------------------------------
  for (p <- 0 until IssueParams.nIntRd) {
    val conflict = DataPathParams.intRdGroups
      .get(p)
      .map { members =>
        PopCount(VecInit(members.map(m => intArb.io.reqValid(m.exuIdx)(m.srcIdx)))) > 1.U
      }
      .getOrElse(false.B)
    val cnt      = RegInit(0.U(32.W))
    cnt                      := cnt + conflict.asUInt
    io.perf.intRdConflict(p) := cnt
  }
  for (p <- 0 until IssueParams.nFpRd) {
    val conflict = DataPathParams.fpRdGroups
      .get(p)
      .map { members =>
        PopCount(VecInit(members.map(m => fpArb.io.reqValid(m.exuIdx)(m.srcIdx)))) > 1.U
      }
      .getOrElse(false.B)
    val cnt      = RegInit(0.U(32.W))
    cnt                     := cnt + conflict.asUInt
    io.perf.fpRdConflict(p) := cnt
  }
  for (p <- 0 until IssueParams.nIntWb) {
    val members  = IssueParams.allExus.filter(_.intWbPort == p)
    val conflict = members.map(e => wbCollide.io.intConflict(e.exuIdx)).reduceOption(_ || _).getOrElse(false.B)
    val cnt      = RegInit(0.U(32.W))
    cnt                      := cnt + conflict.asUInt
    io.perf.intWbConflict(p) := cnt
  }
  for (p <- 0 until IssueParams.nFpWb) {
    val members  = IssueParams.allExus.filter(_.fpWbPort == p)
    val conflict = members.map(e => wbCollide.io.fpConflict(e.exuIdx)).reduceOption(_ || _).getOrElse(false.B)
    val cnt      = RegInit(0.U(32.W))
    cnt                     := cnt + conflict.asUInt
    io.perf.fpWbConflict(p) := cnt
  }

  // The late event sum can carry at most once into the high part.
  def eventCount(event: UInt): UInt = {
    val count = RegInit(0.U(32.W))
    val split = event.getWidth
    val low   = count(split - 1, 0) +& event
    val high  = count >> split
    count := Cat(Mux(low(split), high +% 1.U, high), low(split - 1, 0))
    count
  }
  io.perf.data0BlockRead := eventCount(PopCount(readFailedVec))
  io.perf.data0BlockWb         := eventCount(
    PopCount(
      (0 until nExu).map(e => io.fromIQ(e).valid && (!intWbOkVec(e) || !fpWbOkVec(e)))
    )
  )
  io.perf.data0BlockForward    := eventCount(PopCount(forwardCancelVec))
  io.perf.data0BlockLoad       := eventCount(PopCount(loadCancelVec))
  io.perf.data0BlockTotal      := eventCount(PopCount(data0BlockVec))
  io.perf.readPriorityAttempts := eventCount(boostExuOH.orR.asUInt)
  io.perf.regCacheMiss         :=
    (if (params.enableRegCache)
       eventCount(PopCount((0 until nExu).flatMap(e => (0 until numSrc).map(s => io.fromIQ(e).valid && rcMiss(e)(s)))))
     else 0.U)

}
