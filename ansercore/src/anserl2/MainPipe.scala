/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._

import chisel3.{debug => _, _}
import chisel3.util._

/** Transmit context carried across s4/s5 while outputs wait for acceptance. */
class MainPipeStage(p: CacheParams) extends Bundle {
  val task          = new TaskBundle(p)
  val data          = new DSBlock(p)
  val pendUpRsp     = Bool()
  val pendUpDat     = Bool()
  val pendDownReq   = Bool()
  val pendDownRsp   = Bool()
  val pendDownDat   = Bool()
  val pendDct       = Bool()
  val datFromDS     = Bool()
  val victimCapture = Bool()
  val doneEn        = Bool()
}

/** MainPipe s3-s5. s3 owns the decision boundary: MSHR allocation, directory writes, DataStorage access, and transmit
  * task generation. Every transmit output retries from stage registers at s4 and s5 (priority s5 > s4 > s3) until its
  * queue accepts it, so a task never disappears under consumer backpressure. A forwarded Snoop holds its Home data task
  * and DCT task together until both queues can accept them. mshrDone is emitted once per MSHR task when all of its
  * outputs have been accepted; a completion that loses the single mshrDone port advances as an empty shell and pulses
  * at the next stage (s5 always wins the port, so pulses never drop).
  */
class MainPipe(p: CacheParams) extends Module {
  val io = IO(new Bundle {
    val taskFromArb_s2       = Input(Valid(new TaskBundle(p)))
    val dirResp_s3           = Input(Valid(new DirResult(p)))
    val replResp_s3          = Input(Valid(new ReplacerResult(p)))
    val refillBufResp_s3     = Input(Valid(new DSBlock(p)))
    val writeBackBufResp_s3  = Input(Valid(new DSBlock(p)))
    val dsRdata_s5           = Input(new DSBlock(p))
    val dsError_s5           = Input(Bool())
    val mshrAlloc_s3         = Output(Valid(new MSHRRequest(p)))
    val mshrAllocPtr         = Input(UInt(p.mshrBits.W))
    val sliceId              = Input(UInt(p.sliceBits.W))
    val cchiTXRSPTask        = Decoupled(new TaskBundle(p))
    val cchiTXDATTask        = Decoupled(new TaskWithData(p))
    val chiTXREQTask         = Decoupled(new TaskBundle(p))
    val chiTXRSPTask         = Decoupled(new TaskBundle(p))
    val chiTXDATTask         = Decoupled(new TaskWithData(p))
    val chiDCTTask           = Decoupled(new TaskWithData(p))
    val metaWReq             = Output(Valid(new MetaWrite(p)))
    val tagWReq              = Output(Valid(new TagWrite(p)))
    val mshrDone             = Output(Valid(UInt(p.mshrBits.W)))
    val writeBackDrainDone   = Output(Valid(UInt(p.wbbBits.W)))
    val writeBackAlloc       = Output(Valid(new TaskBundle(p)))
    val writeBackAllocId     = Input(UInt(p.wbbBits.W))
    val snoopDataDone        = Output(Valid(UInt(p.wbbBits.W)))
    val nestedwb             = Output(Valid(new NestedWriteback(p)))
    val nestedwbData         = Output(new DSBlock(p))
    val nestedwbDataValid    = Input(Bool())
    val victimWrite          = Output(Valid(new WBBWrite(p)))
    val victimDataReady      = Output(Valid(UInt(p.mshrBits.W)))
    val victimDataDone       = Output(Valid(UInt(p.mshrBits.W)))
    val victimInvalidateDone = Output(Valid(UInt(p.mshrBits.W)))
    val cmoLineDone          = Output(Bool())
    val dsReq_s3             = Output(Valid(new DSRequest(p)))
    val dsWdata_s3           = Output(new DSBlock(p))
    val statusVecToTX        = Output(Vec(3, Valid(new PipeStatusWithCCHI(p))))
    val prefetchTrain        = Decoupled(new prefetch.PrefetchTrain(p))
    val prefetchResp         = Decoupled(new prefetch.PrefetchResponse(p))
    val prefetchRespCount    = Output(UInt(4.W))
    val prefetchTrainCount   = Output(UInt(3.W))
    val prefetchTrainDropped = Output(Bool())
  })

  // ---------------- s3 decision ----------------
  val task = io.taskFromArb_s2.bits
  val dir  = Wire(new DirResult(p))
  dir := io.dirResp_s3.bits
  when(task.useMetaSnapshot) {
    dir.hit  := task.dirHit
    dir.meta := task.meta.asUInt.asTypeOf(new MetaEntry(p))
    dir.way  := task.way
    dir.tag  := task.tag
    dir.set  := task.set
  }
  when(task.snpHitVictim) {
    dir.hit  := task.snpHitVictimMeta.state =/= CacheState.I.asUInt
    dir.meta := task.snpHitVictimMeta.asUInt.asTypeOf(new MetaEntry(p))
    dir.way  := task.way
    dir.tag  := task.tag
    dir.set  := task.set
  }
  val transactionClass = CompactChiTransaction.classify(task, dir)
  val isSnoop            = transactionClass.isSnoop
  val isCopySnoop        = io.taskFromArb_s2.valid && task.copySnoopData && io.writeBackBufResp_s3.valid
  val isVictimCapture    = io.taskFromArb_s2.valid && task.captureVictim
  val isCmoMeta          = io.taskFromArb_s2.valid && task.cmoMetaOnly
  val isVictimInvalidate = io.taskFromArb_s2.valid && task.invalidateVictim
  val isDrain            = io.taskFromArb_s2.valid && task.mshrTask && task.drainWriteBack && io.writeBackBufResp_s3.valid
  val refillRetry        = io.taskFromArb_s2.valid && task.mshrTask && task.refill &&
    io.replResp_s3.valid && io.replResp_s3.bits.retry
  val refillSnapshot     = task.useMetaSnapshot && (task.earlyRefill || task.refillUseReservedWay)
  val refillWay          = Mux(task.refillUseReservedWay, task.way, io.replResp_s3.bits.way)
  val refillMeta         = Mux(task.refillUseReservedWay, dir.meta, io.replResp_s3.bits.meta)
  val isReplay           = io.taskFromArb_s2.valid && task.mshrTask && task.refill &&
    (io.replResp_s3.valid || refillSnapshot) && !refillRetry
  // CMO completion and CopyBackWrData are independent MSHR obligations. A CMO
  // victim copyback retains the original opcode but is not a CompCMO task.
  val isMshrCmo          =
    io.taskFromArb_s2.valid && task.mshrTask && !task.cmoMetaOnly && !task.copySnoopData && !task.captureVictim &&
      !task.sendVictimReq && !task.sendVictimData && !task.invalidateVictim &&
      transactionClass.isCmo && !task.refill
  val isReqSnoopReplay   =
    io.taskFromArb_s2.valid && task.mshrTask && !task.cmoMetaOnly && !task.copySnoopData && !task.captureVictim &&
      task.channel === TaskChannel.Req &&
      !task.refill && !task.sendVictimReq && !transactionClass.isCmo && !task.sendVictimData && !task.invalidateVictim &&
      (transactionClass.isRead || task.opcode === InternalOpcode.MakeUnique)
  val active             = io.taskFromArb_s2.valid && !refillRetry &&
    (io.dirResp_s3.valid || task.useMetaSnapshot || task.snpHitVictim || isCopySnoop || isVictimCapture ||
      isReplay || isMshrCmo || isReqSnoopReplay || isDrain ||
      task.sendVictimData ||
      (task.mshrTask && isSnoop))
  val trainQueue         = Module(new Queue(new prefetch.PrefetchTrain(p), 4))
  // Merge intent is already committed when its first replay reaches s3.
  // Snapshot it even if replacement retry cancels this cycle's installation;
  // MSHRCtl consumed the one-shot token at dispatch, so later retries must not train again.
  val trainingBoundary   = active || (refillRetry && task.prefetchMergedDemand)
  val makeUniqueDemand   = task.opcode === InternalOpcode.MakeUnique
  val trainDemand        =
    trainingBoundary && (!task.mshrTask || task.prefetchMergedDemand) && task.channel === TaskChannel.Req &&
      !task.fromL2pft && (transactionClass.isRead || makeUniqueDemand) && !task.denied && !dir.error && !dir.meta.tagErr
  trainQueue.io.enq.valid               := trainDemand && (!dir.hit || dir.meta.prefetch || task.prefetchMergedDemand)
  trainQueue.io.enq.bits.address        := CacheAddress.restore(task.tag, task.set, io.sliceId, 0.U(6.W))
  trainQueue.io.enq.bits.vaddr          := task.vaddr
  trainQueue.io.enq.bits.vaddrValid     := task.vaddrValid
  trainQueue.io.enq.bits.unique         := task.opcode === InternalOpcode.ReadUnique || makeUniqueDemand
  trainQueue.io.enq.bits.source         := task.srcID
  trainQueue.io.enq.bits.hit            := dir.hit || task.prefetchMergedDemand
  trainQueue.io.enq.bits.prefetched     := dir.meta.prefetch || task.prefetchMergedDemand
  trainQueue.io.enq.bits.prefetchSource := Mux(task.prefetchMergedDemand, task.prefetchSource, dir.meta.prefetchSrc)
  trainQueue.io.enq.bits.requestSource  := task.opcode
  trainQueue.io.enq.bits.demand         := true.B
  trainQueue.io.enq.bits.traceTag       := task.upstreamTraceTag
  io.prefetchTrain                      <> trainQueue.io.deq
  io.prefetchTrainCount                 := trainQueue.io.count
  io.prefetchTrainDropped               := trainQueue.io.enq.valid && !trainQueue.io.enq.ready
  val feedbackQueue = Module(new Queue(new prefetch.PrefetchResponse(p), 10))
  io.prefetchResp      <> feedbackQueue.io.deq
  io.prefetchRespCount := feedbackQueue.io.count

  val isMaintenance      = transactionClass.isCmo
  val isMiss             = !Mux(isReplay, true.B, dir.hit)
  val flushInvalid       = active && task.cmoAll && !dir.hit && !task.mshrTask
  val isEvent            = task.opcode === InternalOpcode.Evict ||
    task.opcode === InternalOpcode.WriteBackFull
  val snoopNeedsUpstream = isSnoop && !task.snpHitVictim && dir.hit && dir.meta.client
  val doDct              = isSnoop && DownstreamSnoopTable.dctRequired(task.chiOpcode, dir.hit) &&
    !dir.error && !dir.meta.tagErr && !task.denied
  // A different client or alias requires a snoop; the current owner does not.
  val selfClient         = dir.meta.client && dir.meta.clientID === task.srcID &&
    Alias.equal(dir.meta.alias, task.alias, p)
  val reqNeedsUpstream   = !isSnoop && dir.hit && dir.meta.client && !selfClient &&
    (transactionClass.isRead || task.opcode === InternalOpcode.MakeUnique)
  val reqNeedsPermission = !isSnoop && dir.hit &&
    (task.opcode === InternalOpcode.ReadUnique || task.opcode === InternalOpcode.MakeUnique) &&
    dir.meta.state === CacheState.SC
  val needsMshr          = active && !task.mshrTask && !task.snpHitVictim && !isEvent && !flushInvalid &&
    (snoopNeedsUpstream || doDct || reqNeedsUpstream || reqNeedsPermission || !isSnoop &&
      (isMiss || isMaintenance))

  io.mshrAlloc_s3.valid            := needsMshr
  io.mshrAlloc_s3.bits.task        := task
  io.mshrAlloc_s3.bits.task.tag    := Mux(task.cmoAll, dir.tag, task.tag)
  io.mshrAlloc_s3.bits.task.denied := task.denied || dir.error || dir.meta.tagErr
  io.mshrAlloc_s3.bits.dirResult   := dir

  val cmoComplete        = isMshrCmo
  val isStash            = transactionClass.isStash
  val stashRefillReady   = isReplay && isStash && io.refillBufResp_s3.valid &&
    (io.replResp_s3.bits.meta.state === CacheState.I || task.victimComplete)
  val localStashComplete = active && !needsMshr && !task.mshrTask && isStash
  val readUniqueNoData   = CompactChiTransaction.readUniqueWithoutData(task, dir, p)
  val permissionComplete = isReqSnoopReplay && task.opcode === InternalOpcode.MakeUnique ||
    (isReqSnoopReplay || isReplay && !task.replProbe && !task.earlyRefill) && readUniqueNoData
  val localNoData        = active && !needsMshr && !task.mshrTask &&
    (task.opcode === InternalOpcode.Evict ||
      task.opcode === InternalOpcode.WriteBackFull ||
      task.opcode === InternalOpcode.MakeUnique || readUniqueNoData)

  // Downstream Snoop response construction from the documented table: the
  // data-back responses encode the data's dirtiness, no-data responses
  // encode the post-snoop local state (I when the snoop removes the copy).
  val snoopState          = Mux(dir.hit, dir.meta.state, CacheState.I)
  val snoopError          = task.denied || dir.error || dir.meta.tagErr
  val snoopNextState      = Mux(
    snoopError,
    CacheState.I,
    DownstreamSnoopTable.finalState(task.chiOpcode, snoopState, task.snpHitVictim, task.snpHitVictimToClean),
  )
  val snoopInvalidatesNow = snoopNextState === CacheState.I
  val snoopNeedsData      = isSnoop && !task.denied && !dir.error &&
    DownstreamSnoopTable.dataReturned(task.chiOpcode, dir.hit, snoopState, task.retToSrc, task.snpHitVictim)
  val snoopResp           = Mux(
    snoopError,
    0.U,
    DownstreamSnoopTable.response(
      task.chiOpcode,
      dir.hit,
      snoopState,
      task.retToSrc,
      task.snpHitVictim,
      task.snpHitVictimToClean,
    ),
  )
  val snoopFwdState       = Mux(
    doDct,
    DownstreamSnoopTable.fwdState(task.chiOpcode, dir.hit, snoopState, task.snpHitVictim, task.snpHitVictimToClean),
    0.U,
  )

  val refillDataAvailable = isReplay && (io.refillBufResp_s3.valid ||
    task.opcode === InternalOpcode.MakeUnique)
  // The early critical beat is data-only and never installs, so a pending
  // Victim must not hold it back; the full-line replay keeps the protection.
  val victimBlocksRefill  = refillDataAvailable && !task.earlyRefill && !task.denied && !task.dirHit &&
    refillMeta.state =/= CacheState.I && !task.victimComplete
  // A completed reverse-Snoop copy is newer than DataStorage. Do not capture
  // that stale array line again while the Victim is waiting to write back.
  val dirtyVictimCapture  = victimBlocksRefill && !refillMeta.client && !task.replaceData
  val replayDataValid     = refillDataAvailable && !victimBlocksRefill && !task.replProbe
  val installRefill       = replayDataValid && !task.denied && !task.earlyRefill &&
    task.opcode =/= InternalOpcode.MakeUnique && !readUniqueNoData
  val makeUniqueInstall   = replayDataValid && task.opcode === InternalOpcode.MakeUnique && !task.denied
  val snoopWbbData        = active && isSnoop &&
    (task.mshrTask && task.replaceData || task.snpHitVictim && task.snpHitVictimWithData) &&
    io.writeBackBufResp_s3.valid
  val reqWbbData          = isReqSnoopReplay && task.replaceData && io.writeBackBufResp_s3.valid
  val reqSnoopStorageRead = isReqSnoopReplay && !task.replaceData && !task.denied &&
    task.opcode =/= InternalOpcode.MakeUnique && !readUniqueNoData
  val victimTxData        = active && task.mshrTask && task.sendVictimData &&
    io.writeBackBufResp_s3.valid
  val dirtyCmoCapture     = active && !task.mshrTask && needsMshr &&
    (task.opcode === InternalOpcode.CleanShared || task.opcode === InternalOpcode.CleanInvalid) &&
    dir.hit && !dir.meta.client && dir.meta.state === CacheState.UD

  // ---------------- s3 transmit wants ----------------
  val fwdSnoopOpcode = doDct

  val s3UpRspWant       = localNoData || (cmoComplete && !task.cmoAll) ||
    ((localStashComplete || stashRefillReady) && task.expCompStash) || permissionComplete ||
    makeUniqueInstall
  val deniedRead        = active && task.mshrTask && task.denied && transactionClass.isRead &&
    !task.sendVictimData && !task.sendVictimReq && !task.copySnoopData && !task.captureVictim && !task.invalidateVictim
  val s3UpDatWant       = deniedRead || (replayDataValid && !isStash &&
    task.opcode =/= InternalOpcode.MakeUnique && !readUniqueNoData) ||
    (reqWbbData && task.opcode =/= InternalOpcode.MakeUnique && !readUniqueNoData)
  val s3DeferUpDat      = (active && !needsMshr && !task.mshrTask &&
    transactionClass.isRead && !readUniqueNoData) || reqSnoopStorageRead
  val writableRequester = p.writableRequesters.toSeq.sorted
    .map(id => task.srcID === id.U)
    .foldLeft(false.B)(_ || _)
  val grantCleanUnique  = s3DeferUpDat && !task.mshrTask && dir.hit &&
    task.opcode === InternalOpcode.ReadShared && writableRequester &&
    dir.meta.state === CacheState.UC && !dir.meta.client &&
    !task.denied && !task.corrupt && !dir.error && !dir.meta.tagErr && !dir.meta.dataErr
  val grantRefillUnique = installRefill && task.readSharedRefillUnique
  val snoopDsRead       = active && isSnoop && !needsMshr && !snoopWbbData && (snoopNeedsData || doDct)
  val s3DeferDownDat    = snoopDsRead && snoopNeedsData
  val s3DeferDct        = snoopDsRead && doDct
  val s3DctWant         = active && !needsMshr && snoopWbbData && doDct
  val s3DownRspWant     = active && isSnoop && !needsMshr && !snoopNeedsData
  val s3DownDatWant     = snoopWbbData && snoopNeedsData || victimTxData

  // s3 copy of the task with every transmit field resolved.
  val s3TxTask = Wire(new TaskBundle(p))
  s3TxTask := task
  val freshBufferedData = replayDataValid || snoopWbbData || reqWbbData || isDrain || isCopySnoop
  s3TxTask.corrupt := task.corrupt || (!freshBufferedData && dir.meta.dataErr)
  when(s3UpRspWant) {
    when(task.opcode === InternalOpcode.WriteBackFull) {
      s3TxTask.way  := dir.way
      s3TxTask.dbID := io.writeBackAllocId
    }
    s3TxTask.resp    := Mux(
      task.denied,
      CompactCHIResp.I,
      Mux(task.opcode === InternalOpcode.MakeUnique || readUniqueNoData, CompactCHIResp.UC, CompactCHIResp.I),
    )
    s3TxTask.denied  := task.denied
    s3TxTask.corrupt := task.corrupt || dir.error
  }
  when(s3UpDatWant || s3DeferUpDat) {
    s3TxTask.beatMask := Mux(task.beatMask.orR, task.beatMask, Fill(p.beatCount, 1.U(1.W)))
    s3TxTask.resp     := Mux(
      task.denied,
      CompactCHIResp.I,
      Mux(
        task.opcode === InternalOpcode.ReadUnique || grantCleanUnique || grantRefillUnique,
        CompactCHIResp.UC,
        Mux(task.opcode === InternalOpcode.ReadShared, CompactCHIResp.SC, CompactCHIResp.I),
      ),
    )
  }
  when(s3DownRspWant) {
    s3TxTask.chiOpcode := Mux(doDct, DownstreamResponseOpcode.SnpRespFwded, DownstreamResponseOpcode.SnpResp)
    s3TxTask.resp      := snoopResp
    s3TxTask.denied    := task.denied || dir.error || dir.meta.tagErr
    s3TxTask.fwdState  := snoopFwdState
    s3TxTask.tgtID     := task.srcID
  }
  when(!victimTxData && (s3DownDatWant || s3DeferDownDat)) {
    s3TxTask.chiOpcode := Mux(fwdSnoopOpcode, DownstreamDataOpcode.SnpRespDataFwded, DownstreamDataOpcode.SnpRespData)
    s3TxTask.resp      := snoopResp
    s3TxTask.fwdState  := snoopFwdState
    s3TxTask.tgtID     := task.srcID
    s3TxTask.dbID      := task.txnID
  }
  when(dirtyCmoCapture) {
    s3TxTask.mshrId := io.mshrAllocPtr
  }

  val s3CapData = Mux(
    deniedRead,
    0.U.asTypeOf(new DSBlock(p)),
    Mux(
      s3UpDatWant,
      Mux(reqWbbData, io.writeBackBufResp_s3.bits, io.refillBufResp_s3.bits),
      Mux(s3DownDatWant || s3DctWant, io.writeBackBufResp_s3.bits, 0.U.asTypeOf(new DSBlock(p))),
    ),
  )
  val s3DoneEn  =
    task.mshrTask && !task.drainWriteBack && !task.cmoMetaOnly && !task.copySnoopData && !task.captureVictim &&
      !task.sendVictimData && !task.sendVictimReq && !task.invalidateVictim && !task.earlyRefill && !task.replProbe && !victimBlocksRefill

  // ---------------- stage registers ----------------
  val s4       = RegInit(0.U.asTypeOf(new MainPipeStage(p)))
  val s4_valid = RegInit(false.B)
  val s5       = RegInit(0.U.asTypeOf(new MainPipeStage(p)))
  val s5_valid = RegInit(false.B)

  // ---------------- per-target outputs, priority s5 > s4 > s3 ----------------
  val upRspFrom5 = s5_valid && s5.pendUpRsp
  val upRspFrom4 = s4_valid && s4.pendUpRsp && !upRspFrom5
  val upRspFrom3 = active && s3UpRspWant && !upRspFrom5 && !upRspFrom4
  io.cchiTXRSPTask.valid := upRspFrom5 || upRspFrom4 || upRspFrom3
  io.cchiTXRSPTask.bits  := Mux(upRspFrom5, s5.task, Mux(upRspFrom4, s4.task, s3TxTask))
  val upRspFire3 = upRspFrom3 && io.cchiTXRSPTask.ready
  val upRspFire4 = upRspFrom4 && io.cchiTXRSPTask.ready
  val upRspFire5 = upRspFrom5 && io.cchiTXRSPTask.ready

  val upDatFrom5 = s5_valid && s5.pendUpDat
  val upDatFrom4 = s4_valid && s4.pendUpDat && !upDatFrom5 && !s4.datFromDS
  val upDatFrom3 = active && s3UpDatWant && !upDatFrom5 && !upDatFrom4
  io.cchiTXDATTask.valid := upDatFrom5 || upDatFrom4 || upDatFrom3
  val upDatSel = Mux(upDatFrom5, s5.task, Mux(upDatFrom4, s4.task, s3TxTask))
  io.cchiTXDATTask.bits.task         := upDatSel
  io.cchiTXDATTask.bits.task.corrupt := upDatSel.corrupt ||
    (upDatFrom5 && s5.datFromDS && io.dsError_s5)
  io.cchiTXDATTask.bits.data         := Mux(
    upDatFrom5,
    Mux(s5.datFromDS, io.dsRdata_s5, s5.data),
    Mux(upDatFrom4, s4.data, s3CapData),
  )
  val upDatFire3 = upDatFrom3 && io.cchiTXDATTask.ready
  val upDatFire4 = upDatFrom4 && io.cchiTXDATTask.ready
  val upDatFire5 = upDatFrom5 && io.cchiTXDATTask.ready

  val downReqFrom5 = s5_valid && s5.pendDownReq
  val downReqFrom4 = s4_valid && s4.pendDownReq && !downReqFrom5
  val downReqFrom3 = active && task.sendVictimReq && !downReqFrom5 && !downReqFrom4
  io.chiTXREQTask.valid := downReqFrom5 || downReqFrom4 || downReqFrom3
  io.chiTXREQTask.bits  := Mux(downReqFrom5, s5.task, Mux(downReqFrom4, s4.task, s3TxTask))
  val downReqFire3 = downReqFrom3 && io.chiTXREQTask.ready
  val downReqFire4 = downReqFrom4 && io.chiTXREQTask.ready
  val downReqFire5 = downReqFrom5 && io.chiTXREQTask.ready

  val downRspFrom5 = s5_valid && s5.pendDownRsp
  val downRspFrom4 = s4_valid && s4.pendDownRsp && !downRspFrom5
  val downRspFrom3 = active && s3DownRspWant && !downRspFrom5 && !downRspFrom4
  io.chiTXRSPTask.valid := downRspFrom5 || downRspFrom4 || downRspFrom3
  io.chiTXRSPTask.bits  := Mux(downRspFrom5, s5.task, Mux(downRspFrom4, s4.task, s3TxTask))
  val downRspFire3 = downRspFrom3 && io.chiTXRSPTask.ready
  val downRspFire4 = downRspFrom4 && io.chiTXRSPTask.ready
  val downRspFire5 = downRspFrom5 && io.chiTXRSPTask.ready

  // Home and DCT tasks retire independently. DCT is offered only after the
  // downstream Snoop response has been accepted.
  val downDatFrom5 = s5_valid && s5.pendDownDat
  val downDatFrom4 = s4_valid && s4.pendDownDat && !downDatFrom5 && !s4.datFromDS
  val downDatFrom3 = active && s3DownDatWant && !downDatFrom5 && !downDatFrom4
  io.chiTXDATTask.valid := downDatFrom5 || downDatFrom4 || downDatFrom3
  val downDatSel = Mux(downDatFrom5, s5.task, Mux(downDatFrom4, s4.task, s3TxTask))
  io.chiTXDATTask.bits.task          := downDatSel
  io.chiTXDATTask.bits.task.beatMask := Fill(p.beatCount, 1.U(1.W))
  io.chiTXDATTask.bits.task.corrupt  := downDatSel.corrupt ||
    (downDatFrom5 && s5.datFromDS && io.dsError_s5)
  val downDatData = Mux(downDatFrom5, Mux(s5.datFromDS, io.dsRdata_s5, s5.data), Mux(downDatFrom4, s4.data, s3CapData))
  io.chiTXDATTask.bits.data := downDatData
  val downDatFire3 = downDatFrom3 && io.chiTXDATTask.ready
  val downDatFire4 = downDatFrom4 && io.chiTXDATTask.ready
  val downDatFire5 = downDatFrom5 && io.chiTXDATTask.ready
  val dctFrom5     = s5_valid && s5.pendDct &&
    ((!s5.pendDownDat || downDatFire5) && (!s5.pendDownRsp || downRspFire5))
  val dctFrom4     = s4_valid && s4.pendDct && !s4.datFromDS && !dctFrom5 &&
    ((!s4.pendDownDat || downDatFire4) && (!s4.pendDownRsp || downRspFire4))
  val dctFrom3     = s3DctWant && !dctFrom5 && !dctFrom4 && (downDatFire3 || downRspFire3)
  io.chiDCTTask.valid := dctFrom5 || dctFrom4 || dctFrom3
  val dctSel = Mux(dctFrom5, s5.task, Mux(dctFrom4, s4.task, s3TxTask))
  io.chiDCTTask.bits.task           := dctSel
  io.chiDCTTask.bits.task.beatMask  := Fill(p.beatCount, 1.U(1.W))
  io.chiDCTTask.bits.task.chiOpcode := DownstreamDataOpcode.CompData
  io.chiDCTTask.bits.task.tgtID     := dctSel.fwdNID
  io.chiDCTTask.bits.task.txnID     := dctSel.fwdTxnID
  io.chiDCTTask.bits.task.homeNID   := dctSel.srcID
  io.chiDCTTask.bits.task.dbID      := dctSel.txnID
  io.chiDCTTask.bits.task.resp      := dctSel.fwdState
  io.chiDCTTask.bits.task.corrupt   := dctSel.corrupt || (dctFrom5 && s5.datFromDS && io.dsError_s5)
  io.chiDCTTask.bits.data           := Mux(dctFrom5, Mux(s5.datFromDS, io.dsRdata_s5, s5.data), Mux(dctFrom4, s4.data, s3CapData))

  val dctFire3 = dctFrom3 && io.chiDCTTask.ready
  val dctFire4 = dctFrom4 && io.chiDCTTask.ready
  val dctFire5 = dctFrom5 && io.chiDCTTask.ready

  val downDatFire = downDatFire3 || downDatFire4 || downDatFire5
  io.victimDataDone.valid := downDatFire && downDatSel.sendVictimData
  io.victimDataDone.bits  := downDatSel.mshrId

  // ---------------- s3 side effects ----------------
  val snoopInvalidates   = snoopInvalidatesNow
  val dsReq_q            = RegInit(0.U.asTypeOf(new DSRequest(p)))
  val dsWdata_q          = RegInit(0.U.asTypeOf(new DSBlock(p)))
  val drainInstalls      = isDrain && !task.denied && !io.nestedwbDataValid
  val nestedDirectoryHit = io.dirResp_s3.valid && io.dirResp_s3.bits.hit &&
    io.dirResp_s3.bits.tag === task.tag && io.dirResp_s3.bits.way === task.way
  val cleanVictimStore   = victimTxData && task.opcode === InternalOpcode.CleanShared && !task.denied
  val snoopInstalls      = snoopWbbData && (!task.snpHitVictim || nestedDirectoryHit) &&
    !task.denied && snoopNextState =/= CacheState.I
  val reqSnoopInstalls   = reqWbbData && !task.denied && task.opcode =/= InternalOpcode.MakeUnique && !readUniqueNoData
  val localRead          = active && !needsMshr && !task.mshrTask && transactionClass.isRead && !readUniqueNoData
  io.dsReq_s3.valid := localRead || snoopDsRead || snoopInstalls || reqSnoopInstalls || reqSnoopStorageRead ||
    dirtyVictimCapture || dirtyCmoCapture || isVictimCapture || drainInstalls || cleanVictimStore || installRefill
  val dsReqComputed = Wire(new DSRequest(p))
  dsReqComputed.set := task.set
  dsReqComputed.way := Mux(isReplay, refillWay, Mux(task.mshrTask, task.way, dir.way))
  val dsWdataComputed = Mux(
    isDrain || reqWbbData || snoopWbbData || cleanVictimStore,
    io.writeBackBufResp_s3.bits,
    Mux(isReplay, io.refillBufResp_s3.bits, 0.U.asTypeOf(new DSBlock(p))),
  )
  dsReqComputed.wen := installRefill || drainInstalls || reqSnoopInstalls || snoopInstalls || cleanVictimStore
  when(io.dsReq_s3.valid) {
    dsReq_q   := dsReqComputed
    dsWdata_q := dsWdataComputed
  }
  io.dsReq_s3.bits  := Mux(io.dsReq_s3.valid, dsReqComputed, dsReq_q)
  io.dsWdata_s3     := Mux(io.dsReq_s3.valid, dsWdataComputed, dsWdata_q)

  val evictMetaWrite       = active && !task.mshrTask && task.channel === TaskChannel.Evt &&
    task.opcode === InternalOpcode.Evict && dir.hit
  val localReqMetaWrite    = active && !needsMshr && !task.mshrTask && dir.hit &&
    (task.opcode === InternalOpcode.ReadShared ||
      task.opcode === InternalOpcode.ReadUnique || task.opcode === InternalOpcode.MakeUnique)
  val reqSnoopMetaWrite    =
    (isReqSnoopReplay || isReplay && !task.replProbe && !task.earlyRefill && readUniqueNoData) && !task.denied
  val snoopMetaWrite       = active && isSnoop && dir.hit && !needsMshr &&
    (!task.snpHitVictim || nestedDirectoryHit) &&
    (snoopError || task.mshrTask || DownstreamSnoopTable.metaWrite(task.chiOpcode, dir.hit, snoopState))
  val cmoMetaWrite         = cmoComplete && dir.hit && !task.denied
  val errorInvalidate      = active && task.denied &&
    (task.mshrTask && dir.hit && !task.sendVictimData && !task.sendVictimReq && !task.copySnoopData && !task.captureVictim ||
      isDrain && !io.nestedwbDataValid)
  val invalidateCmoAtAlloc = active && !task.mshrTask && dir.hit &&
    (task.opcode === InternalOpcode.CleanInvalid || task.opcode === InternalOpcode.MakeInvalid)
  val drainMetaWrite       = drainInstalls
  io.metaWReq.valid     := isVictimInvalidate || installRefill || makeUniqueInstall || snoopMetaWrite || cmoMetaWrite || isCmoMeta || invalidateCmoAtAlloc || errorInvalidate ||
    localReqMetaWrite || reqSnoopMetaWrite || drainMetaWrite || evictMetaWrite
  io.metaWReq.bits.set  := task.set
  io.metaWReq.bits.way  := Mux(
    installRefill || makeUniqueInstall,
    refillWay,
    Mux(isDrain || reqSnoopMetaWrite || isCmoMeta, task.way, dir.way),
  )
  io.metaWReq.bits.meta := Mux(installRefill || makeUniqueInstall, refillMeta, dir.meta)
  val localReqMetaState = Mux(
    task.opcode === InternalOpcode.MakeUnique,
    CacheState.UC,
    Mux(
      task.opcode === InternalOpcode.ReadShared && !grantCleanUnique,
      Mux(dir.meta.state === CacheState.UD, CacheState.UD, CacheState.SC),
      dir.meta.state,
    ),
  )
  when(isVictimInvalidate || errorInvalidate) {
    io.metaWReq.bits.meta.state       := CacheState.I
    io.metaWReq.bits.meta.client      := false.B
    io.metaWReq.bits.meta.clientState := 0.U
  }.elsewhen(installRefill) {
    io.metaWReq.bits.meta.state       := Mux(
      task.refillDirty,
      CacheState.UD,
      Mux(
        task.opcode === InternalOpcode.ReadUnique || task.opcode === InternalOpcode.StashUnique ||
          grantRefillUnique || (task.stashRefillUnique && !task.corrupt),
        CacheState.UC,
        CacheState.SC,
      ),
    )
    io.metaWReq.bits.meta.client      := InternalOpcode.needsCompAck(task.opcode)
    io.metaWReq.bits.meta.clientState := Mux(InternalOpcode.needsCompAck(task.opcode), s3TxTask.resp(1, 0), 0.U)
    io.metaWReq.bits.meta.clientID    := Mux(InternalOpcode.needsCompAck(task.opcode), task.srcID, 0.U)
    io.metaWReq.bits.meta.alias       := task.alias
    io.metaWReq.bits.meta.prefetch    := task.fromL2pft
    io.metaWReq.bits.meta.prefetchSrc := Mux(task.fromL2pft, task.prefetchSource, 0.U)
    io.metaWReq.bits.meta.accessed    := !task.fromL2pft
    io.metaWReq.bits.meta.dataErr     := task.corrupt
  }.elsewhen(makeUniqueInstall) {
    io.metaWReq.bits.meta.state       := CacheState.UC
    io.metaWReq.bits.meta.client      := true.B
    io.metaWReq.bits.meta.clientState := 2.U
    io.metaWReq.bits.meta.clientID    := task.srcID
    io.metaWReq.bits.meta.alias       := task.alias
    io.metaWReq.bits.meta.accessed    := true.B
    io.metaWReq.bits.meta.dataErr     := task.corrupt
  }.elsewhen(snoopMetaWrite) {
    io.metaWReq.bits.meta.state := snoopNextState
    when(snoopWbbData)(io.metaWReq.bits.meta.dataErr := task.corrupt)
    when(snoopInvalidates) {
      io.metaWReq.bits.meta.client      := false.B
      io.metaWReq.bits.meta.clientState := 0.U
    }
  }.elsewhen(invalidateCmoAtAlloc) {
    io.metaWReq.bits.meta.state       := CacheState.I
    io.metaWReq.bits.meta.client      := false.B
    io.metaWReq.bits.meta.clientState := 0.U
  }.elsewhen(isCmoMeta) {
    io.metaWReq.bits.meta.state := Mux(dir.meta.state === CacheState.UD, CacheState.UC, dir.meta.state)
  }.elsewhen(cmoMetaWrite) {
    io.metaWReq.bits.meta.state   := Mux(
      task.opcode === InternalOpcode.CleanShared,
      Mux(dir.meta.state === CacheState.SC, CacheState.SC, CacheState.UC),
      CacheState.I,
    )
    io.metaWReq.bits.meta.client  := task.opcode === InternalOpcode.CleanShared && dir.meta.client
    when(task.opcode =/= InternalOpcode.CleanShared)(io.metaWReq.bits.meta.clientState := 0.U)
    io.metaWReq.bits.meta.dataErr := task.corrupt
  }.elsewhen(evictMetaWrite) {
    // Evict invalidates the upstream copy; L2 keeps its state and stored data.
    io.metaWReq.bits.meta.client      := false.B
    io.metaWReq.bits.meta.clientState := 0.U
  }.elsewhen(localReqMetaWrite) {
    io.metaWReq.bits.meta.state       := localReqMetaState
    io.metaWReq.bits.meta.client      := true.B
    io.metaWReq.bits.meta.clientState := Mux(
      task.opcode === InternalOpcode.ReadShared && !grantCleanUnique,
      CompactCHIResp.SC(1, 0),
      CompactCHIResp.UC(1, 0),
    )
    io.metaWReq.bits.meta.clientID    := task.srcID
    io.metaWReq.bits.meta.alias       := task.alias
    io.metaWReq.bits.meta.accessed    := true.B
  }.elsewhen(reqSnoopMetaWrite) {
    io.metaWReq.bits.meta.state    := Mux(
      task.opcode === InternalOpcode.MakeUnique,
      CacheState.UC,
      Mux(
        task.opcode === InternalOpcode.ReadOnce || dir.meta.state === CacheState.UD,
        dir.meta.state,
        Mux(task.opcode === InternalOpcode.ReadUnique, CacheState.UC, CacheState.SC),
      ),
    )
    io.metaWReq.bits.meta.client   := dir.meta.client || InternalOpcode.needsCompAck(task.opcode)
    when(InternalOpcode.needsCompAck(task.opcode)) {
      io.metaWReq.bits.meta.clientState := Mux(task.opcode === InternalOpcode.ReadShared, 1.U, 2.U)
      io.metaWReq.bits.meta.clientID    := task.srcID
    }
    io.metaWReq.bits.meta.alias    := Mux(InternalOpcode.needsCompAck(task.opcode), task.alias, dir.meta.alias)
    when(reqWbbData)(io.metaWReq.bits.meta.dataErr := task.corrupt)
    io.metaWReq.bits.meta.accessed := true.B
  }.elsewhen(drainMetaWrite) {
    io.metaWReq.bits.meta         := 0.U.asTypeOf(new MetaEntry(p))
    io.metaWReq.bits.meta.state   := CacheState.UD
    io.metaWReq.bits.meta.client  := false.B
    io.metaWReq.bits.meta.dataErr := task.corrupt
  }
  // Directory writes are accepted in s3; this is separate from target replay completion.
  io.victimInvalidateDone.valid := active && isVictimInvalidate
  io.victimInvalidateDone.bits := task.mshrId
  assert(
    !isVictimInvalidate || task.mshrTask && task.useMetaSnapshot && !task.denied,
    "Victim cleanup must use its own metadata snapshot, not the target error context",
  )

  io.tagWReq.valid    := installRefill || makeUniqueInstall
  io.tagWReq.bits.set := task.set
  io.tagWReq.bits.way := refillWay
  io.tagWReq.bits.tag := task.tag

  io.writeBackAlloc.valid        := active && !task.mshrTask &&
    task.opcode === InternalOpcode.WriteBackFull
  io.writeBackAlloc.bits         := s3TxTask
  when(io.writeBackAlloc.valid) {
    assert(dir.hit, "WriteBackFull registration misses the inclusive directory")
  }
  io.nestedwb.valid              := active && (isDrain || isCopySnoop || isSnoop && !needsMshr)
  io.nestedwb.bits.set           := task.set
  io.nestedwb.bits.tag           := task.tag
  io.nestedwb.bits.cSetDirty     := isDrain || isCopySnoop
  // Snoop data copied into the WBB may retain SC/UC even when an invalidating
  // upstream data transfer would clear the client state.
  io.nestedwb.bits.cRetainClient := isCopySnoop
  io.nestedwb.bits.bInvDirty     := isSnoop && task.snpHitVictim && !task.snpHitVictimToClean &&
    task.chiOpcode =/= DownstreamSnoopOpcode.SnpQuery &&
    task.chiOpcode =/= DownstreamSnoopOpcode.SnpStashShared &&
    task.chiOpcode =/= DownstreamSnoopOpcode.SnpStashUnique
  io.nestedwb.bits.bToClean      := isSnoop && snoopMetaWrite && io.metaWReq.bits.meta.state =/= CacheState.UD
  io.nestedwb.bits.bToShared     := isSnoop && snoopMetaWrite && io.metaWReq.bits.meta.state === CacheState.SC
  io.nestedwb.bits.bToInvalid    := isSnoop && snoopMetaWrite && io.metaWReq.bits.meta.state === CacheState.I
  io.nestedwb.bits.denied        := task.denied
  io.nestedwb.bits.corrupt       := task.corrupt
  io.nestedwbData                := io.writeBackBufResp_s3.bits
  io.snoopDataDone.bits          := task.writeBackId
  io.writeBackDrainDone.valid    := active && isDrain
  io.writeBackDrainDone.bits     := task.writeBackId
  io.cmoLineDone                 := flushInvalid || cmoComplete && task.cmoAll

  // ---------------- stage advance ----------------
  val s3PendUpRsp     = active && s3UpRspWant && !upRspFire3
  val s3PendUpDat     = (active && s3UpDatWant && !upDatFire3) || s3DeferUpDat
  val s3PendDownReq   = active && task.sendVictimReq && !downReqFire3
  val s3PendDownRsp   = active && s3DownRspWant && !downRspFire3
  val s3PendDownDat   = (active && s3DownDatWant && !downDatFire3) || s3DeferDownDat
  val s3PendDct       = s3DctWant && !dctFire3 || s3DeferDct
  val s3PendAny       = s3PendUpRsp || s3PendUpDat || s3PendDownReq || s3PendDownRsp || s3PendDownDat || s3PendDct
  val s3VictimCapture = dirtyVictimCapture || dirtyCmoCapture || isVictimCapture

  // A completed MSHR task that loses the mshrDone port advances as an empty
  // shell and pulses one stage later.
  val s4AllFired          = (!s4.pendUpRsp || upRspFire4) && (!s4.pendUpDat || upDatFire4) &&
    (!s4.pendDownReq || downReqFire4) && (!s4.pendDownRsp || downRspFire4) && (!s4.pendDownDat || downDatFire4) &&
    (!s4.pendDct || dctFire4) && !s4.victimCapture
  val s5AllFired          = (!s5.pendUpRsp || upRspFire5) && (!s5.pendUpDat || upDatFire5) &&
    (!s5.pendDownReq || downReqFire5) && (!s5.pendDownRsp || downRspFire5) && (!s5.pendDownDat || downDatFire5) &&
    (!s5.pendDct || dctFire5)
  val s4DoneClaim         = s4_valid && (s4.doneEn || s4.task.pftResp) && s4AllFired
  val s5DoneClaim         = s5_valid && (s5.doneEn || s5.task.pftResp) && s5AllFired
  val s3LocalPrefetchDone = active && localStashComplete && task.pftResp
  val s3DoneClaim         = active && (s3DoneEn || s3LocalPrefetchDone) && !s3PendAny && !s3VictimCapture && !flushInvalid
  val s3Pulse             = s3DoneClaim && !s4DoneClaim && !s5DoneClaim
  val s4Pulse             = s4DoneClaim && !s5DoneClaim
  io.mshrDone.valid := (s3Pulse && s3DoneEn) || (s4Pulse && s4.doneEn) || (s5DoneClaim && s5.doneEn)
  io.mshrDone.bits  := Mux(
    s5DoneClaim && s5.doneEn,
    s5.task.mshrId,
    Mux(s4Pulse && s4.doneEn, s4.task.mshrId, task.mshrId),
  )

  val prefetchDoneTask = Mux(s5DoneClaim, s5.task, Mux(s4Pulse, s4.task, task))
  feedbackQueue.io.enq.valid               := (s5DoneClaim || s4Pulse || s3Pulse) && prefetchDoneTask.pftResp
  feedbackQueue.io.enq.bits.address        := prefetchDoneTask.prefetchAddress(p.addrBits - 1, 0)
  feedbackQueue.io.enq.bits.vaddr          := prefetchDoneTask.vaddr
  feedbackQueue.io.enq.bits.prefetchSource := prefetchDoneTask.prefetchSource
  feedbackQueue.io.enq.bits.denied         := prefetchDoneTask.denied
  feedbackQueue.io.enq.bits.traceTag       := prefetchDoneTask.prefetchTraceTag
  assert(
    !feedbackQueue.io.enq.valid || feedbackQueue.io.enq.ready,
    "prefetch completion lost its reserved feedback slot",
  )

  // The single completion port prioritizes s5 > s4 > s3. A losing stage keeps
  // its completion obligation as a data-free shell in the next stage.
  val s3Advance  = active && (s3PendAny || s3VictimCapture || (s3DoneClaim && !s3Pulse))
  val s5Ready    = !s5_valid || s5AllFired
  val s4Retires  = s4_valid && s4AllFired && ((!s4.doneEn && !s4.task.pftResp) || s4Pulse)
  val s4Advances = s4_valid && !s4Retires && s5Ready
  val s4Ready    = !s4_valid || s4Retires || s4Advances
  val s3Capture  = active && (!s3Advance || s4Ready)
  io.snoopDataDone.valid := s3Capture && task.writeBackId >= p.mshrCount.U &&
    (isCopySnoop && io.nestedwbDataValid || snoopWbbData && !task.snpHitVictim || reqWbbData)
  when(isCopySnoop) {
    assert(io.nestedwbDataValid, "Snoop data copy has no reserved MSHR destination")
  }
  val heldS4DsReady = RegNext(s4_valid && !s5Ready && s4.datFromDS, false.B)
  assert(!(s3Advance && !s4Ready), "MainPipe admission failed to reserve a stage")
  when(s4Ready) {
    s4_valid := s3Advance
  }.otherwise {
    s4.pendUpRsp    := s4.pendUpRsp && !upRspFire4
    s4.pendUpDat    := s4.pendUpDat && !upDatFire4
    s4.pendDownReq  := s4.pendDownReq && !downReqFire4
    s4.pendDownRsp  := s4.pendDownRsp && !downRspFire4
    s4.pendDownDat  := s4.pendDownDat && !downDatFire4
    s4.pendDct      := s4.pendDct && !dctFire4
    s4.doneEn       := s4.doneEn && !s4Pulse
    s4.task.pftResp := s4.task.pftResp && !s4Pulse
    when(heldS4DsReady && s4.datFromDS) {
      s4.data         := io.dsRdata_s5
      s4.task.corrupt := s4.task.corrupt || io.dsError_s5
      s4.datFromDS    := false.B
    }
  }
  when(s3Advance && s4Ready) {
    s4.task          := s3TxTask
    // Victim capture is an intermediate replay. Its terminal token stays
    // Keep the final refill completion in the MSHR until Victim data is sent.
    s4.task.pftResp  := task.pftResp && !needsMshr && !s3Pulse && (!task.mshrTask || s3DoneEn)
    s4.data          := s3CapData
    s4.pendUpRsp     := s3PendUpRsp
    s4.pendUpDat     := s3PendUpDat
    s4.pendDownReq   := s3PendDownReq
    s4.pendDownRsp   := s3PendDownRsp
    s4.pendDownDat   := s3PendDownDat
    s4.pendDct       := s3PendDct
    s4.datFromDS     := s3DeferUpDat || s3DeferDownDat || s3DeferDct || s3VictimCapture
    s4.victimCapture := s3VictimCapture
    s4.doneEn        := s3DoneEn && !s3Pulse
  }
  when(s5Ready) {
    s5_valid := s4Advances
  }.otherwise {
    s5.pendUpRsp     := s5.pendUpRsp && !upRspFire5
    s5.pendUpDat     := s5.pendUpDat && !upDatFire5
    s5.pendDownReq   := s5.pendDownReq && !downReqFire5
    s5.pendDownRsp   := s5.pendDownRsp && !downRspFire5
    s5.pendDownDat   := s5.pendDownDat && !downDatFire5
    s5.pendDct       := s5.pendDct && !dctFire5
    s5.doneEn        := s5.doneEn && !s5DoneClaim
    s5.task.pftResp  := s5.task.pftResp && !s5DoneClaim
    s5.victimCapture := false.B
    when(s5.datFromDS) {
      s5.data         := io.dsRdata_s5
      s5.task.corrupt := s5.task.corrupt || io.dsError_s5
      s5.datFromDS    := false.B
    }
  }
  when(s4Advances) {
    s5.task          := s4.task
    s5.task.pftResp  := s4.task.pftResp && !s4Pulse
    s5.task.corrupt  := s4.task.corrupt || (heldS4DsReady && s4.datFromDS && io.dsError_s5)
    s5.data          := Mux(heldS4DsReady && s4.datFromDS, io.dsRdata_s5, s4.data)
    s5.pendUpRsp     := s4.pendUpRsp && !upRspFire4
    s5.pendUpDat     := s4.pendUpDat && !upDatFire4
    s5.pendDownReq   := s4.pendDownReq && !downReqFire4
    s5.pendDownRsp   := s4.pendDownRsp && !downRspFire4
    s5.pendDownDat   := s4.pendDownDat && !downDatFire4
    s5.pendDct       := s4.pendDct && !dctFire4
    s5.datFromDS     := s4.datFromDS && !heldS4DsReady
    s5.victimCapture := s4.victimCapture
    s5.doneEn        := s4.doneEn && !s4Pulse
  }

  io.victimWrite.valid         := s5_valid && s5.victimCapture
  io.victimWrite.bits.id       := s5.task.mshrId
  io.victimWrite.bits.beatMask := Fill(p.beatCount, 1.U(1.W))
  io.victimWrite.bits.data     := Mux(s5.datFromDS, io.dsRdata_s5, s5.data)
  io.victimDataReady.valid     := s5_valid && s5.victimCapture
  io.victimDataReady.bits      := s5.task.mshrId

  // ---------------- in-flight status for admission accounting ----------------
  io.statusVecToTX(0).valid              := active
  io.statusVecToTX(0).bits.valid         := active
  io.statusVecToTX(0).bits.channel       := task.channel
  io.statusVecToTX(0).bits.mshrTask      := task.mshrTask
  io.statusVecToTX(0).bits.txTarget      := task.txTarget
  io.statusVecToTX(0).bits.needsCompAck  := InternalOpcode.needsCompAck(task.opcode) &&
    !needsMshr && (s3UpRspWant || s3UpDatWant || s3DeferUpDat)
  io.statusVecToTX(0).bits.writeBackFull := task.writeBackFull
  io.statusVecToTX(0).bits.pftResp       := task.pftResp
  io.statusVecToTX(1).valid              := s4_valid
  io.statusVecToTX(1).bits.valid         := s4_valid
  io.statusVecToTX(1).bits.channel       := s4.task.channel
  io.statusVecToTX(1).bits.mshrTask      := s4.task.mshrTask
  io.statusVecToTX(1).bits.txTarget      := pendingTarget(s4)
  io.statusVecToTX(1).bits.needsCompAck  := InternalOpcode.needsCompAck(s4.task.opcode) &&
    (s4.pendUpRsp || s4.pendUpDat)
  io.statusVecToTX(1).bits.writeBackFull := s4.task.writeBackFull
  io.statusVecToTX(1).bits.pftResp       := s4.task.pftResp
  io.statusVecToTX(2).valid              := s5_valid
  io.statusVecToTX(2).bits.valid         := s5_valid
  io.statusVecToTX(2).bits.channel       := s5.task.channel
  io.statusVecToTX(2).bits.mshrTask      := s5.task.mshrTask
  io.statusVecToTX(2).bits.txTarget      := pendingTarget(s5)
  io.statusVecToTX(2).bits.needsCompAck  := InternalOpcode.needsCompAck(s5.task.opcode) &&
    (s5.pendUpRsp || s5.pendUpDat)
  io.statusVecToTX(2).bits.writeBackFull := s5.task.writeBackFull
  io.statusVecToTX(2).bits.pftResp       := s5.task.pftResp

  assert(
    !(s3UpRspWant && (s3UpDatWant || s3DownDatWant || s3DownRspWant ||
      s3DeferUpDat || s3DeferDownDat)),
    "s3 task claims more than one transmit class",
  )
  assert(!(s3DownRspWant && (s3DownDatWant || s3DeferDownDat)), "s3 Snoop claims both a response and a data task")
  assert(
    !(isSnoop && DownstreamSnoopTable.retToSrcIllegal(task.chiOpcode) && task.retToSrc),
    "Snoop with illegal RetToSrc request",
  )
  assert(!(io.replResp_s3.valid && !task.mshrTask), "replacement results are only valid for MSHR replay tasks")
  when(io.taskFromArb_s2.valid && task.refillUseReservedWay) {
    assert(
      task.mshrTask && task.refill && task.useMetaSnapshot && !task.replProbe &&
        !task.dirHit && dir.meta.state === CacheState.I && !dir.meta.client && !io.replResp_s3.valid,
      "refill bypass requires a reserved empty way and its snapshot",
    )
  }

  private def pendingTarget(s: MainPipeStage): UInt = {
    val t = Wire(Vec(TxTarget.width, Bool()))
    t.foreach(_ := false.B)
    t(TxTarget.CchiRsp) := s.pendUpRsp
    t(TxTarget.CchiDat) := s.pendUpDat
    t(TxTarget.ChiReq)  := s.pendDownReq
    t(TxTarget.ChiRsp)  := s.pendDownRsp
    t(TxTarget.ChiDat)  := s.pendDownDat
    t(TxTarget.Dct)     := s.pendDct
    t.asUInt
  }

  if (debug.ChiselDB.isEnabled) {
    val row = Wire(new debug.MainPipeEntry(p))
    row.slice       := io.sliceId; row.channel   := task.channel; row.opcode  := task.opcode
    row.srcID       := task.srcID; row.txnID     := task.txnID; row.tag       := task.tag; row.set := task.set
    row.tagAlias    := task.alias; row.mshrTask  := task.mshrTask; row.mshrId := task.mshrId
    row.dirHit      := dir.hit; row.dirWay       := dir.way; row.clientID     := dir.meta.clientID
    row.clientAlias := dir.meta.alias; row.state := dir.meta.state.asUInt
    row.allocate    := io.mshrAlloc_s3.valid
    debug.ChiselDB
      .createTable("L2MP", new debug.MainPipeEntry(p), basicDB = true)
      .log(row, active, "MainPipe.s3", clock, reset)
  }
}
