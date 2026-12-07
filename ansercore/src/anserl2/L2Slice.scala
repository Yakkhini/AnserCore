/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._

import anserl2.utils.StableArbiter

import chisel3._
import chisel3.util._

/** Slice ingress shell. It wires the implemented protocol ingress, request buffering, entrance arbitration, directory
  * lookup, and MSHR broadcasts. MainPipe and transaction completion are intentionally separate stages.
  */
class L2Slice(c: CompactCHIParams, d: ChiParams, p: CacheParams, trackVirtualAddress: Boolean = false) extends Module {
  require(d.addrBits == p.addrBits, "downstream CHI address width must match the cache address width")
  require(p.mshrCount >= 2, "L2Slice needs at least two MSHRs to reserve one for snoops")

  val io = IO(new Bundle {
    val req                  = Flipped(Decoupled(new CompactCHIReqFlit(c, p.wayBits)))
    val vaddr                = Input(UInt(ProtocolWidths.vaddr.W))
    val vaddrValid           = Option.when(trackVirtualAddress)(Input(Bool()))
    val prefetchTask         = Flipped(Decoupled(new PrefetchReq(p)))
    val queuedPrefetchHit    = Output(Bool())
    val mayCancelHint        = Input(Bool())
    val canceledHint         = Output(Bool())
    val evt                  = Flipped(Decoupled(new CompactCHIEvtFlit(c, p.wayBits)))
    val sliceId              = Input(UInt(p.sliceBits.W))
    val l2NodeId             = Input(UInt(d.nodeIdBits.W))
    val homeNodeId           = Input(UInt(d.nodeIdBits.W))
    val upRsp                = Decoupled(new CompactCHIDownRspFlit(c))
    val upDat                = Decoupled(new CompactCHIDownDatFlit(c))
    val upSnp                = Decoupled(new CompactCHISnpFlit(c))
    val upRspIn              = Flipped(Decoupled(new CompactCHIUpRspFlit(c)))
    val upDatIn              = Flipped(Decoupled(new CompactCHIUpDatFlit(c)))
    val downReq              = Decoupled(new chi.CHIREQ(d))
    val downRsp              = Flipped(Decoupled(new chi.CHIRSP(d)))
    val downDat              = Flipped(Decoupled(new chi.CHIDAT(d)))
    val downSnp              = Flipped(Decoupled(new chi.CHISNP(d)))
    val downTxRsp            = Decoupled(new chi.CHIRSP(d))
    val downTxDat            = Decoupled(new chi.CHIDAT(d))
    val taskToPipe_s2        = Output(Valid(new TaskBundle(p)))
    val dirResp_s3           = Output(Valid(new DirResult(p)))
    val replResp_s3          = Output(Valid(new ReplacerResult(p)))
    val msInfo               = Output(Vec(p.mshrCount, Valid(new MSHRInfo(p))))
    val resetFinish          = Output(Bool())
    val flush                = Input(Bool())
    val flushDone            = Output(Bool())
    val prefetchTrain        = Decoupled(new prefetch.PrefetchTrain(p))
    val prefetchResp         = Decoupled(new prefetch.PrefetchResponse(p))
    val prefetchTrainDropped = Output(Bool())
    val resources            = Output(new ResourceStatus(p))
    val replayStalls         = Option.when(p.observeReplayStalls)(Output(new ReplayStalls(p)))
    val directorySet         = Input(UInt(Widths.index(p.sets).W))
    val directoryWay         = Input(UInt(p.wayBits.W))
    val directoryEntry       = Output(new DirectoryEntryObservation(p))
    val dataStorageEntry     = Output(new DSBlock(p))
    val dataStorageError     = Output(Bool())
  })

  val rxreq      = Module(new CCHIRXREQ(c, p, trackVirtualAddress))
  val rxevt      = Module(new CCHIRXEVT(c, p))
  val reqBuffer  = Module(new RequestBuffer(p))
  val requestArb = Module(new RequestArb(p))
  val directory  = Module(new Directory(p))
  val mshrCtl    = Module(new MSHRCtl(c, d, p))
  val mainPipe   = Module(new MainPipe(p))
  mainPipe.io.sliceId     := io.sliceId
  io.prefetchTrain        <> mainPipe.io.prefetchTrain
  io.prefetchResp         <> mainPipe.io.prefetchResp
  io.prefetchTrainDropped := mainPipe.io.prefetchTrainDropped
  val dataStorage     = Module(new DataStorage(p))
  val txRsp           = Module(new CCHITXRSP(c, p))
  val txDat           = Module(new CCHITXDAT(c, p))
  val txReq           = Module(new chi.TXREQ(d, p))
  val refillBuffer    = Module(new RefillBuffer(p))
  val writeBackBuffer = Module(new WriteBackBuffer(p))
  val rxSnp           = Module(new chi.RXSNP(d, p))
  val txSnp           = Module(new CCHITXSNP(c))
  val upRxRsp         = Module(new CCHIRXRSP(c))
  val upRxDat         = Module(new CCHIRXDAT(c, p))
  val upstreamRespCtl = Module(new UpstreamRespCtl(c, p))
  val writeBackCtl    = Module(new WriteBackCtl(c, p))
  val downTxRsp       = Module(new chi.TXRSP(d, p))
  val downTxDat       = Module(new chi.TXDAT(d, p))
  val dctTxDat        = Module(new chi.TXDAT(d, p))
  val txReqBlock      = Wire(new chi.TXBlockBundle)
  val downTxRspBlock  = Wire(new chi.TXRSPBlockBundle)
  val downTxDatBlock  = Wire(new chi.TXDATBlockBundle)
  val dctTxDatBlock   = Wire(new chi.TXDATBlockBundle)
  val dctTxDatFull    = Wire(Bool())
  txReqBlock     := txReq.io.toReqArb
  downTxRspBlock := downTxRsp.io.toReqArb
  downTxDatBlock := downTxDat.io.toReqArb
  dctTxDatBlock  := dctTxDat.io.toReqArb
  dctTxDatFull   := dctTxDat.io.block
  dontTouch(txReqBlock)
  dontTouch(dctTxDatFull)
  dontTouch(dctTxDat.io.block)
  val downDatArb     = Module(new StableArbiter(new chi.CHIDAT(d), 2))
  val taskQueueDepth = math.max(4, p.mshrCount)
  val cchiRspQueue   = Module(new Queue(new TaskBundle(p), taskQueueDepth))
  // An empty data queue must not add a cycle. flow bypasses only while empty;
  // a busy queue still registers the task.
  val cchiDatQueue   = Module(new Queue(new TaskWithData(p), taskQueueDepth, flow = true))
  val chiRspQueue    = Module(new Queue(new TaskBundle(p), taskQueueDepth))
  val chiDatQueue    = Module(new Queue(new TaskWithData(p), taskQueueDepth))
  val dctQueue       = Module(new Queue(new TaskWithData(p), taskQueueDepth))
  val flushCtl       = Module(new FlushCtl(p))
  val reqEntranceArb = Module(new StableArbiter(new TaskBundle(p), 2))
  val mshrTaskArb    = Module(new StableArbiter(new TaskBundle(p), 2))
  val mshrFree_q     = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  mshrFree_q := VecInit(Seq.fill(p.mshrCount)(false.B))
  when(mainPipe.io.mshrDone.valid) {
    mshrFree_q(mainPipe.io.mshrDone.bits) := true.B
  }

  rxreq.io.req                <> io.req
  rxreq.io.vaddr              := io.vaddr
  rxreq.io.vaddrValid.foreach(_ := io.vaddrValid.get)
  rxreq.io.prefetchTask       <> io.prefetchTask
  reqBuffer.io.prefetchLookup := io.prefetchTask.bits
  reqBuffer.io.mayCancelHint  := io.mayCancelHint
  io.canceledHint             := reqBuffer.io.canceledHint
  io.queuedPrefetchHit        := reqBuffer.io.queuedPrefetchHit
  reqBuffer.io.in             <> rxreq.io.task

  rxevt.io.evt            <> io.evt
  requestArb.io.evtTask   <> rxevt.io.task
  reqEntranceArb.io.in(0) <> reqBuffer.io.out
  reqEntranceArb.io.in(1) <> flushCtl.io.task
  requestArb.io.reqTask   <> reqEntranceArb.io.out
  val flushStarted = RegInit(false.B)
  val drained      = mshrCtl.io.count === 0.U && reqBuffer.io.empty && !rxreq.io.task.valid && !rxevt.io.task.valid &&
    !requestArb.io.replayStatus.valid && !requestArb.io.pending_s2.valid &&
    !requestArb.io.taskToPipe_s2.valid && !mainPipe.io.statusVecToTX.map(_.valid).reduce(_ || _) &&
    !writeBackCtl.io.info.map(_.valid).reduce(_ || _) && !upstreamRespCtl.io.info.map(_.valid).reduce(_ || _)
  when(!io.flush)(flushStarted := false.B)
    .elsewhen(!flushStarted && drained)(flushStarted := true.B)
  flushCtl.io.flush := io.flush && flushStarted
  flushCtl.io.lineDone := mainPipe.io.cmoLineDone
  // Hold Flush tasks while any downstream Snoop task sits in s2-s5. Only
  // registered stage indicators feed this so the hold does not close a
  // combinational loop back through the entrance arbitration.
  flushCtl.io.snpBlock :=
    (requestArb.io.statusVecToTX(1).valid && requestArb.io.statusVecToTX(1).bits.channel === TaskChannel.Snp) ||
      mainPipe.io.statusVecToTX.map(s => s.valid && s.bits.channel === TaskChannel.Snp).reduce(_ || _)
  io.flushDone := flushCtl.io.done

  rxSnp.io.rxsnp            <> io.downSnp
  rxSnp.io.msInfo           := mshrCtl.io.msInfo
  rxSnp.io.wbbInfo          := writeBackCtl.io.info
  requestArb.io.snpTask     <> rxSnp.io.task
  mshrTaskArb.io.in(0)      <> mshrCtl.io.mshrTask
  mshrTaskArb.io.in(1)      <> writeBackCtl.io.drainTask
  requestArb.io.mshrTask    <> mshrTaskArb.io.out
  requestArb.io.fromMSHRCtl := mshrCtl.io.block
  // Reserve MSHRs for ordinary tasks already accepted into s2/s3. Their
  // directory outcomes are not known at admission, so count the worst case.
  val pendingAllocations  = PopCount(
    Seq(
      requestArb.io.statusVec(1).valid && !requestArb.io.statusVec(1).bits.mshrTask &&
        requestArb.io.statusVec(1).bits.channel =/= TaskChannel.Evt,
      requestArb.io.taskToPipe_s2.valid && !requestArb.io.taskToPipe_s2.bits.mshrTask &&
        requestArb.io.taskToPipe_s2.bits.channel =/= TaskChannel.Evt,
    )
  )
  val allocatedAndPending = mshrCtl.io.count +& pendingAllocations
  requestArb.io.fromMSHRCtl.blockREQ := allocatedAndPending >= (p.mshrCount - 1).U
  requestArb.io.fromMSHRCtl.blockSNP := allocatedAndPending >= p.mshrCount.U
  // Transmit task admission accounting: every task already in the pipe
  // (s2/s3 by declared target, s4/s5 by pending target) plus the tasks
  // already queued reserve a slot in their target queue, so an in-flight
  // task can never reach a full queue. Upstream queues reserve two slots for MSHR
  // replay admission. Downstream TXRSP/TXDAT reserve them for the Snoop entrance
  // instead, as CoupledL2 TXRSP/TXDAT (blockSinkB at full, blockMSHR at full-2);
  // MSHR replay (victim data, MSHR-owned Snoop responses) blocks at full-2.
  // DCT keeps the replay reservation: a forwarded Snoop's DCT replay is an MSHR
  // replay (s_dct gates noSchedule), so the new-DCT entrance blocks at full-2.
  def txQueueCount(target: Int): UInt   = target match {
    case TxTarget.CchiRsp => cchiRspQueue.io.count
    case TxTarget.CchiDat => cchiDatQueue.io.count
    case TxTarget.ChiRsp  => chiRspQueue.io.count +& downTxRsp.io.queued
    case TxTarget.ChiDat  => chiDatQueue.io.count +& downTxDat.io.queued
    case TxTarget.Dct     => dctQueue.io.count +& dctTxDat.io.queued
  }
  def txInflight(target: Int): UInt     = {
    val s2Status  = requestArb.io.statusVecToTX(1)
    val s3Task    = requestArb.io.taskToPipe_s2
    val s4Status  = mainPipe.io.statusVecToTX(1)
    val s5Status  = mainPipe.io.statusVecToTX(2)
    val replay    = requestArb.io.replayStatus
    val pipeTasks = Seq(
      replay.valid && replay.bits.txTarget(target),
      s2Status.valid && s2Status.bits.txTarget(target),
      s3Task.valid && s3Task.bits.txTarget(target),
      s4Status.valid && s4Status.bits.txTarget(target),
      s5Status.valid && s5Status.bits.txTarget(target),
    )
    txQueueCount(target) +& PopCount(pipeTasks)
  }
  def txNearFull(target:   Int): Bool   = txInflight(target) >= taskQueueDepth.U
  def txDemandFull(target: Int): Bool   = txInflight(target) >= (taskQueueDepth - 2).U
  // RSP reservations cover both queues and every already-admitted pipe task.
  // The pre-queue stages an existing reservation; it does not create another
  // taskQueueDepth of credits on top of the reference FIFO's full/full-2 budget.
  // SPEC: IHI0050E.b §14.2.1 requires credited physical flits to be retained;
  // these internal reservation equations preserve the reference caller contract.
  val downRspInflight                   = txInflight(TxTarget.ChiRsp)
  val downRspFull                       = downTxRspBlock.blockSnpReqEntrance ||
    downRspInflight >= taskQueueDepth.U
  val downRspMSHRFull                   = downTxRspBlock.blockMSHRReqEntrance ||
    downRspInflight >= (taskQueueDepth - 2).U
  assert(downRspInflight <= taskQueueDepth.U, "downstream RSP reservation overflow")
  // Enqueuing an already-admitted pipeline task only transfers its reservation.
  when(chiRspQueue.io.enq.fire) {
    assert(downRspInflight <= taskQueueDepth.U, "downstream RSP enqueue has no reservation")
  }
  when(chiRspQueue.io.deq.fire) {
    assert(downTxRsp.io.queued < taskQueueDepth.U, "downstream RSP FIFO has no reserved slot")
  }
  val downDatInflight                   = txInflight(TxTarget.ChiDat)
  val dctInflight                       = txInflight(TxTarget.Dct)
  // TXDAT's serializer owns its active line separately, as in the reference;
  // these credits cover both staging/FIFO queues and future pipeline tasks.
  val downDatFull                       = downTxDatBlock.blockSnpReqEntrance || downDatInflight >= taskQueueDepth.U
  val downDatMSHRFull                   = downTxDatBlock.blockMSHRReqEntrance ||
    downDatInflight >= (taskQueueDepth - 2).U
  // Preserve the existing dedicated DCT port policy: new Snoops stop at full-2,
  // while already-owned MSHR DCT replays can use the full queue reservation.
  val dctSnoopFull                      = dctTxDatBlock.blockMSHRReqEntrance || dctInflight >= (taskQueueDepth - 2).U
  val dctReplayFull                     = dctTxDatBlock.blockSnpReqEntrance || dctInflight >= taskQueueDepth.U
  assert(downDatInflight <= taskQueueDepth.U, "downstream DAT reservation overflow")
  assert(dctInflight <= taskQueueDepth.U, "DCT reservation overflow")
  when(chiDatQueue.io.deq.fire) {
    assert(downTxDat.io.queued < taskQueueDepth.U, "downstream DAT FIFO has no reserved slot")
  }
  when(dctQueue.io.deq.fire) {
    assert(dctTxDat.io.queued < taskQueueDepth.U, "DCT FIFO has no reserved slot")
  }
  requestArb.io.fromMainPipe := 0.U.asTypeOf(new BlockInfo)
  requestArb.io.fromMainPipe.blockCmo := flushCtl.io.snpBlock
  val pendingResponseContexts           = PopCount(
    Seq(
      requestArb.io.replayStatus.valid && InternalOpcode.needsCompAck(requestArb.io.replayStatus.bits.opcode) &&
        (requestArb.io.replayStatus.bits.txTarget(TxTarget.CchiRsp) ||
          requestArb.io.replayStatus.bits.txTarget(TxTarget.CchiDat)),
      requestArb.io.statusVecToTX(1).valid && requestArb.io.statusVecToTX(1).bits.needsCompAck,
    ) ++
      mainPipe.io.statusVecToTX.map(s => s.valid && s.bits.needsCompAck)
  )
  requestArb.io.fromUpResp := upstreamRespCtl.io.freeCount <= pendingResponseContexts
  val pendingPrefetchResponses          = PopCount(
    Seq(
      requestArb.io.replayStatus.valid && requestArb.io.replayStatus.bits.pftResp,
      requestArb.io.pending_s2.valid && requestArb.io.pending_s2.bits.pftResp,
      requestArb.io.taskToPipe_s2.valid && requestArb.io.taskToPipe_s2.bits.pftResp,
    ) ++
      mainPipe.io.statusVecToTX.drop(1).map(s => s.valid && s.bits.pftResp)
  )
  requestArb.io.fromPrefetchResp := mainPipe.io.prefetchRespCount +& pendingPrefetchResponses >= 10.U
  when(mainPipe.io.statusVecToTX(2).valid) {
    val s5Target = mainPipe.io.statusVecToTX(2).bits.txTarget
    assert(!s5Target(TxTarget.CchiRsp) || cchiRspQueue.io.enq.ready, "s5 task lost its upstream response queue slot")
    assert(!s5Target(TxTarget.CchiDat) || cchiDatQueue.io.enq.ready, "s5 task lost its upstream data queue slot")
    assert(!s5Target(TxTarget.ChiRsp) || chiRspQueue.io.enq.ready, "s5 task lost its downstream response queue slot")
    assert(
      !(s5Target(TxTarget.ChiDat) && !(chiDatQueue.io.enq.ready &&
        (!s5Target(TxTarget.Dct) || dctQueue.io.enq.ready))),
      "s5 task lost its downstream data/DCT queue slot",
    )
  }
  requestArb.io.fromUpTXRSP := txDemandFull(TxTarget.CchiRsp)
  requestArb.io.fromUpTXDAT := txDemandFull(TxTarget.CchiDat)
  requestArb.io.fromDownTXREQ := txReq.io.block
  requestArb.io.fromDownTXRSP := downRspFull
  requestArb.io.fromDownTXDAT := downDatFull
  requestArb.io.fromDownDCT := dctSnoopFull
  val replayTxBlock                     = Wire(Vec(TxTarget.width, Bool()))
  replayTxBlock.foreach(_ := false.B)
  for (target <- Seq(TxTarget.CchiRsp, TxTarget.CchiDat, TxTarget.Dct)) {
    replayTxBlock(target) := txNearFull(target)
  }
  replayTxBlock(TxTarget.ChiRsp) := downRspMSHRFull
  replayTxBlock(TxTarget.ChiDat) := downDatMSHRFull
  replayTxBlock(TxTarget.Dct) := dctReplayFull
  replayTxBlock(TxTarget.ChiReq) := txReq.io.block
  requestArb.io.replayTxBlock := replayTxBlock.asUInt
  requestArb.io.msInfo := mshrCtl.io.msInfo

  reqBuffer.io.mshrInfo       := mshrCtl.io.msInfo
  reqBuffer.io.mainPipeBlock  := VecInit(Seq.fill(2)(false.B))
  reqBuffer.io.taskFromArb_s2 := requestArb.io.taskToPipe_s2
  val pendingTask = requestArb.io.pending_s2
  reqBuffer.io.pendingPrefetchLine.valid := pendingTask.valid && !pendingTask.bits.mshrTask &&
    pendingTask.bits.fromL2pft && pendingTask.bits.channel === TaskChannel.Req
  reqBuffer.io.pendingPrefetchLine.bits  := Cat(pendingTask.bits.tag, pendingTask.bits.set)
  reqBuffer.io.s1Entrance                := requestArb.io.s1Entrance
  mshrCtl.io.aMergeTask                  := reqBuffer.io.aMergeTask

  directory.io.observeSet   := io.directorySet
  directory.io.observeWay   := io.directoryWay
  io.directoryEntry         := directory.io.observed
  dataStorage.io.observeSet := io.directorySet
  dataStorage.io.observeWay := io.directoryWay
  io.dataStorageEntry       := dataStorage.io.observed
  io.dataStorageError       := dataStorage.io.observedError
  directory.io.read         <> requestArb.io.dirRead_s1
  directory.io.metaWReq     <> mainPipe.io.metaWReq
  directory.io.tagWReq      <> mainPipe.io.tagWReq
  directory.io.msInfo       := mshrCtl.io.msInfo

  mshrCtl.io.free                 := mshrFree_q
  mshrCtl.io.upRespInfo           := upstreamRespCtl.io.info
  mshrCtl.io.wbfInfo              := writeBackCtl.io.info
  mshrCtl.io.replResp             := directory.io.replResp
  mshrCtl.io.victimDataReady      := mainPipe.io.victimDataReady
  mshrCtl.io.victimDataDone       := mainPipe.io.victimDataDone
  mshrCtl.io.victimInvalidateDone := mainPipe.io.victimInvalidateDone

  mainPipe.io.taskFromArb_s2      := requestArb.io.taskToPipe_s2
  mainPipe.io.dirResp_s3          := directory.io.resp
  mainPipe.io.replResp_s3         := directory.io.replResp
  mainPipe.io.refillBufResp_s3    := refillBuffer.io.resp
  mainPipe.io.writeBackBufResp_s3 := writeBackBuffer.io.resp
  mshrCtl.io.mshrAlloc_s3         <> mainPipe.io.mshrAlloc_s3
  mainPipe.io.mshrAllocPtr        := mshrCtl.io.mshrAllocPtr
  mainPipe.io.dsRdata_s5          := dataStorage.io.rdata
  mainPipe.io.dsError_s5          := dataStorage.io.error
  dataStorage.io.en               := mainPipe.io.dsReq_s3.valid
  dataStorage.io.req              := mainPipe.io.dsReq_s3
  dataStorage.io.wdata            := mainPipe.io.dsWdata_s3

  upstreamRespCtl.io.rspIn <> mainPipe.io.cchiTXRSPTask
  upstreamRespCtl.io.datIn <> mainPipe.io.cchiTXDATTask
  cchiRspQueue.io.enq      <> upstreamRespCtl.io.rspOut
  cchiDatQueue.io.enq      <> upstreamRespCtl.io.datOut
  chiRspQueue.io.enq       <> mainPipe.io.chiTXRSPTask
  chiDatQueue.io.enq       <> mainPipe.io.chiTXDATTask
  dctQueue.io.enq          <> mainPipe.io.chiDCTTask

  txRsp.io.task                      <> cchiRspQueue.io.deq
  txRsp.io.l2NodeId                  := io.l2NodeId
  writeBackCtl.io.alloc              := mainPipe.io.writeBackAlloc
  mainPipe.io.writeBackAllocId       := writeBackCtl.io.allocId
  writeBackCtl.io.dataResp           := upRxDat.io.dataResp
  writeBackCtl.io.drainDone          := mainPipe.io.writeBackDrainDone
  writeBackCtl.io.snoopDataDone      := mainPipe.io.snoopDataDone
  writeBackCtl.io.inflightWbf        := PopCount(
    Seq(
      requestArb.io.statusVec(1).valid && requestArb.io.statusVec(1).bits.writeBackFull,
      requestArb.io.taskToPipe_s2.valid && requestArb.io.taskToPipe_s2.bits.writeBackFull,
    )
  )
  writeBackCtl.io.wbfPending         := requestArb.io.wbfPending
  requestArb.io.fromMSHRCtl.blockEVT := writeBackCtl.io.freeCount <= writeBackCtl.io.inflightWbf
  txDat.io.task                      <> cchiDatQueue.io.deq
  txDat.io.l2NodeId                  := io.l2NodeId
  io.upRsp                           <> txRsp.io.rsp
  io.upDat                           <> txDat.io.dat

  io.downRsp.ready                                   := true.B
  io.downDat.ready                                   := true.B
  assert(
    !io.downRsp.valid || Seq(
      DownstreamResponseOpcode.RespSepData,
      DownstreamResponseOpcode.Comp,
      DownstreamResponseOpcode.CompDBIDResp,
      DownstreamResponseOpcode.RetryAck,
      DownstreamResponseOpcode.PCrdGrant,
    ).map(io.downRsp.bits.opcode === _).reduce(_ || _),
    "unsupported cacheable downstream RSP opcode",
  )
  assert(
    !io.downDat.valid || Seq(DownstreamDataOpcode.CompData, DownstreamDataOpcode.DataSepResp)
      .map(io.downDat.bits.opcode === _)
      .reduce(_ || _),
    "unsupported cacheable downstream DAT opcode",
  )
  assert(
    !io.downDat.valid || !ChiDataIntegrity.checkError(io.downDat.bits.data, io.downDat.bits.dataCheck, d.dataCheckBits),
    "cacheable downstream RXDAT has a DataCheck error",
  )
  mshrCtl.io.chiRXRSP.valid                          := io.downRsp.valid
  mshrCtl.io.chiRXRSP.bits                           := io.downRsp.bits
  mshrCtl.io.chiRXDAT.valid                          := io.downDat.valid
  mshrCtl.io.chiRXDAT.bits                           := io.downDat.bits
  txReq.io.mshrReq                                   <> mshrCtl.io.chiTXREQTask
  txReq.io.pipeReq                                   <> mainPipe.io.chiTXREQTask
  for (i <- 0 until 2) txReq.io.pipeStatusVec(i)     := requestArb.io.statusVecToTX(i)
  for (i <- 0 until 3) txReq.io.pipeStatusVec(i + 2) := mainPipe.io.statusVecToTX(i)
  for (i <- 0 until 2) {
    downTxRsp.io.pipeStatusVec(i) := requestArb.io.statusVecToTX(i)
    val status = requestArb.io.statusVecToTX(i)
    downTxDat.io.pipeStatusVec(i)              := status
    downTxDat.io.pipeStatusVec(i).valid        := status.valid && status.bits.txTarget(TxTarget.ChiDat)
    dctTxDat.io.pipeStatusVec(i)               := status
    dctTxDat.io.pipeStatusVec(i).valid         := status.valid && status.bits.txTarget(TxTarget.Dct)
    dctTxDat.io.pipeStatusVec(i).bits.txTarget :=
      Mux(status.bits.txTarget(TxTarget.Dct), (1 << TxTarget.ChiDat).U, 0.U)
  }
  for (i <- 0 until 3) {
    downTxRsp.io.pipeStatusVec(i + 2) := mainPipe.io.statusVecToTX(i)
    val status = mainPipe.io.statusVecToTX(i)
    downTxDat.io.pipeStatusVec(i + 2)              := status
    downTxDat.io.pipeStatusVec(i + 2).valid        := status.valid && status.bits.txTarget(TxTarget.ChiDat)
    dctTxDat.io.pipeStatusVec(i + 2)               := status
    dctTxDat.io.pipeStatusVec(i + 2).valid         := status.valid && status.bits.txTarget(TxTarget.Dct)
    dctTxDat.io.pipeStatusVec(i + 2).bits.txTarget :=
      Mux(status.bits.txTarget(TxTarget.Dct), (1 << TxTarget.ChiDat).U, 0.U)
  }
  txReq.io.sliceId                                   := io.sliceId
  mshrCtl.io.sliceId                                 := io.sliceId
  txReq.io.l2NodeId                                  := io.l2NodeId
  txReq.io.homeNodeId                                := io.homeNodeId
  io.downReq.valid                                   := txReq.io.out.valid
  io.downReq.bits                                    := txReq.io.out.bits
  txReq.io.out.ready                                 := io.downReq.ready
  refillBuffer.io.w                                  := mshrCtl.io.refillWrite
  refillBuffer.io.read                               := requestArb.io.refillBufRead_s2
  writeBackBuffer.io.read                            := requestArb.io.writeBackBufRead_s2
  writeBackBuffer.io.wRxDat                          := writeBackCtl.io.writeBack
  writeBackBuffer.io.wVictim                         := mainPipe.io.victimWrite
  writeBackBuffer.io.wNested.valid                   := mshrCtl.io.nestedwbDataId.valid
  writeBackBuffer.io.wNested.bits.id                 := mshrCtl.io.nestedwbDataId.bits
  writeBackBuffer.io.wNested.bits.data               := mainPipe.io.nestedwbData
  writeBackBuffer.io.wNested.bits.beatMask           := Fill(p.beatCount, 1.U(1.W))
  mshrCtl.io.nestedwb                                := mainPipe.io.nestedwb
  mainPipe.io.nestedwbDataValid                      := mshrCtl.io.nestedwbDataId.valid
  for (i <- 0 until p.mshrCount) {
    val pending = Seq(requestArb.io.pending_s2, requestArb.io.taskToPipe_s2)
      .map(t => t.valid && t.bits.snpHitVictim && t.bits.snpHitVictimIdx === i.U)
    mshrCtl.io.nestedSnoopPending(i) :=
      (rxSnp.io.nestedPending.valid && rxSnp.io.nestedPending.bits === i.U) || pending.reduce(_ || _)
  }

  writeBackCtl.io.snoopIn          <> mshrCtl.io.cchiSnoopTask
  txSnp.io.task                    <> writeBackCtl.io.snoopOut
  mshrCtl.io.snoopAllocation       := writeBackCtl.io.snoopAlloc
  txSnp.io.l2NodeId                := io.l2NodeId(c.downstreamNodeIdBits - 1, 0)
  io.upSnp                         <> txSnp.io.snp
  upRxRsp.io.rsp                   <> io.upRspIn
  upRxDat.io.dat                   <> io.upDatIn
  writeBackCtl.io.snoopResp.valid  := upRxRsp.io.snpResp.valid
  writeBackCtl.io.snoopResp.bits   := upRxRsp.io.snpResp.bits
  mshrCtl.io.snpResp               := writeBackCtl.io.snoopRespToMSHR
  upRxRsp.io.snpResp.ready         := true.B
  mshrCtl.io.snpDataResp           := writeBackCtl.io.snoopDataToMSHR
  upstreamRespCtl.io.compAck.valid := upRxRsp.io.compAck.valid
  upstreamRespCtl.io.compAck.bits  := upRxRsp.io.compAck.bits
  upRxRsp.io.compAck.ready         := true.B

  downTxRsp.io.pipeRsp            <> chiRspQueue.io.deq
  // A direct CompAck allocates a new RSP reservation. Gate both sides of its
  // handshake with the same aggregate full-2 test; an unaccepted owner remains
  // in MSHRCtl's queue. No ready signal contributes to the source valid.
  downTxRsp.io.mshrRsp.valid      := mshrCtl.io.chiTXRSP.valid && !downRspMSHRFull
  downTxRsp.io.mshrRsp.bits       := mshrCtl.io.chiTXRSP.bits
  // The reference physical LinkMonitor supplies SrcID; keep the local Slice
  // observation boundary in the same node-ID namespace when mapping this port.
  downTxRsp.io.mshrRsp.bits.srcID := io.l2NodeId
  mshrCtl.io.chiTXRSP.ready       := downTxRsp.io.mshrRsp.ready && !downRspMSHRFull
  downTxRsp.io.l2NodeId           := io.l2NodeId
  io.downTxRsp.valid              := downTxRsp.io.out.valid
  io.downTxRsp.bits               := downTxRsp.io.out.bits
  downTxRsp.io.out.ready          := io.downTxRsp.ready
  downTxDat.io.in                 <> chiDatQueue.io.deq
  downTxDat.io.l2NodeId           := io.l2NodeId
  dctTxDat.io.in.valid            := dctQueue.io.deq.valid
  dctTxDat.io.in.bits             := Mux(dctQueue.io.deq.valid, dctQueue.io.deq.bits, 0.U.asTypeOf(new TaskWithData(p)))
  dctTxDat.io.l2NodeId            := io.l2NodeId
  dctQueue.io.deq.ready           := dctTxDat.io.in.ready
  downDatArb.io.in(0)             <> downTxDat.io.out
  downDatArb.io.in(1).valid       := dctTxDat.io.out.valid
  downDatArb.io.in(1).bits        := dctTxDat.io.out.bits
  dctTxDat.io.out.ready           := downDatArb.io.in(1).ready
  io.downTxDat.valid              := downDatArb.io.out.valid
  io.downTxDat.bits               := downDatArb.io.out.bits
  downDatArb.io.out.ready         := io.downTxDat.ready

  io.taskToPipe_s2 := requestArb.io.taskToPipe_s2
  io.dirResp_s3    := directory.io.resp
  io.replResp_s3   := directory.io.replResp
  io.msInfo        := mshrCtl.io.msInfo
  io.resetFinish   := requestArb.io.resetFinish

  // Read-only ownership layers. Retired Refill/WBB array contents are not
  // resources: MSHR/WBF/Snoop contexts own those entries until consumption.
  io.replayStalls.foreach { stalls =>
    stalls.snapshotReplayDirectoryWait := requestArb.io.snapshotReplayDirectoryWait.get
    stalls.victimBlockedRefills        := mshrCtl.io.victimBlockedRefills.get
  }
  io.resources             := 0.U.asTypeOf(new ResourceStatus(p))
  io.resources.ready       := io.resetFinish
  io.resources.mshrs       := mshrCtl.io.count
  io.resources.responses   := PopCount(upstreamRespCtl.io.info.map(_.valid))
  io.resources.writebacks  := writeBackCtl.io.occupancy
  io.resources.requests    := reqBuffer.io.occupancy
  io.resources.queues      := Seq(
    cchiRspQueue.io.count,
    cchiDatQueue.io.count,
    chiRspQueue.io.count,
    downTxRsp.io.queued,
    chiDatQueue.io.count,
    downTxDat.io.queued,
    dctQueue.io.count,
    dctTxDat.io.queued,
    txReq.io.queued,
    mshrCtl.io.queued,
    writeBackCtl.io.queued,
    rxSnp.io.queued,
    mainPipe.io.prefetchTrainCount,
    mainPipe.io.prefetchRespCount,
  ).reduce(_ +& _)
  io.resources.pipeline    := PopCount(
    Seq(
      requestArb.io.replayStatus.valid,
      requestArb.io.pending_s2.valid,
      requestArb.io.taskToPipe_s2.valid,
      refillBuffer.io.resp.valid,
      writeBackBuffer.io.resp.valid,
    ) ++
      mainPipe.io.statusVecToTX.map(_.valid)
  ) +& directory.io.pending
  io.resources.serializers := PopCount(
    Seq(txRsp.io.rsp.valid, txDat.io.dat.valid, downTxRsp.io.out.valid, downTxDat.io.out.valid, dctTxDat.io.out.valid)
  )
  io.resources.controllers := PopCount(
    Seq(
      flushCtl.io.busy,
      upstreamRespCtl.io.held,
      reqBuffer.io.held,
      reqEntranceArb.io.held,
      mshrTaskArb.io.held,
      downDatArb.io.held,
    )
  )
}
