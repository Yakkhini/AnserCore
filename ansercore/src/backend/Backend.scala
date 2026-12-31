// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* AnserCore backend composition root (design section 4.1). CtrlBlock contains Decode, the T1 holding stage, Rename
 * and Dispatch; CSR, ROB, IQ, Scheduler and DataPath connect internally, while the LSU uses the mem interface.
 * External ports carry frontend instructions, FTQ queries and redirects, platform interrupts, time and memory
 * protocols. Commit and scheduling feedback stay internal; debug views expose state for tests. CSR handles real
 * CSR instructions and precise traps, and ROB retirement boundaries produce redirects. Memory and maintenance
 * operations use mem permission/completion handshakes; ordinary arithmetic EXUs remain bring-up stubs.
 */
package ansercore.backend

import ansercore.backend.BackendParameters

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.mem._
import ansercore.backend.datapath._
import ansercore.backend.dispatch._
import ansercore.backend.exu.{EXUBlock, EXUModel}
import ansercore.backend.exu.csr._
import ansercore.backend.issue._
import ansercore.frontend._
import ansercore.backend.rename._
import ansercore.backend.rob.{ROB, ROBCommitIO, ROBDebugIO, ROBParams}

/** Backend debug view for bring-up; excluded from functional handshakes. */
class BackendDebugIO(override val params: BundleParams = BundleParams()) extends CtrlBlockDebugIO(params) {

  /** Internal CSR trap bus; mirrored for bring-up. */
  val trapInstInfo = Output(Valid(new TrapInstInfo(params)))

  /** Dispatch-to-IQ debug view; the actual IQ consumes ready. */
  val iqEnq = Output(Vec(DispatchParams.iqEnqSum, Valid(new ansercore.backend.issue.ScheduleRequest(params))))

  /** Read-only DataPath performance counters. */
  val issuePerf           = MixedVec(IssueParams.allIQs.map(new IssueQueuePerf(_)))
  val datapathPerf        = Output(new DataPathPerf(params))
  val csr                 = Output(new CSRState)
  val rob                 = Output(new ROBDebugIO(params, ROBParams.from(params)))
  val redirectIsInterrupt = Bool()
  val robCommits          = Output(new ROBCommitIO(params, ROBParams.from(params)))
}

/** Backend frontend and LSU protocol ports; external harnesses supply test stubs. */
class BackendIO(
  val params:     BundleParams = BundleParams(),
  enableSimProbe: Boolean      = false,
  enableSoftMMU:  Boolean      = false,
) extends Bundle {
  val frontend    = new ansercore.BackendFrontendIO
  val stallReason = Output(new RenameStallReason)

  val platform   = Input(new CSRPlatformIO)
  val mem        = new BackendMemIO(params)
  val debug      = Output(new BackendDebugIO(params))
  val simProbe   = Option.when(enableSimProbe)(Output(new BackendRecoveryProbe(params)))
  val mmuContext = Option.when(enableSoftMMU)(Output(new CSRMMUContext))
}

class Backend(
  val params:         BundleParams = BundleParams(),
  val csrParams:      CSRParams    = CSRParams(),
  val exuModel:       EXUModel     = EXUModel.Stub,
  val enableSimProbe: Boolean      = false,
  val enableSoftMMU:  Boolean      = false,
  val enableMonitor:  Boolean      = false,
) extends Module {
  require(params.renameWidth == BackendParameters.decodeWidth && params.pcWidth == 64 && params.instructionWidth == 32)
  val io = IO(new BackendIO(params, enableSimProbe, enableSoftMMU))

  val ctrlBlock = Module(new CtrlBlock(params))

  // ---- frontend interface ----
  for (lane <- 0 until params.renameWidth) {
    ctrlBlock.io.in(lane).valid     := io.frontend.fromIFU(lane).valid
    ctrlBlock.io.in(lane).bits      := io.frontend.fromIFU(lane).bits
    io.frontend.fromIFU(lane).ready := ctrlBlock.io.in(lane).ready
  }
  io.stallReason := ctrlBlock.io.stallReason

  // ---- internal backend modules ----
  val pcService = Module(new FrontendPCService(params))
  io.frontend.predQuery <> pcService.io.predQuery
  val csr       = Module(new CSR(params, csrParams))
  val fetchMode = Mux(csr.io.mmuContext.privilege === 3.U, 0.U(4.W), csr.io.mmuContext.satp(63, 60))
  ctrlBlock.io.fetchMode := fetchMode
  pcService.io.fetchMode := fetchMode
  pcService.io.flush     := ctrlBlock.io.redirectOut
  val rob = Module(
    new ROB(
      params,
      writebackPorts    = IssueParams.nCompletion,
      writebackTopology = Some(ansercore.backend.rob.ROBWBTopology.backend),
    )
  )

  pcService.io.retire           := rob.io.pcQuery
  pcService.io.debugRead        := 0.U.asTypeOf(pcService.io.debugRead)
  rob.io.pcResponse             := pcService.io.response
  rob.io.pcResponseIsSequential := pcService.io.responseIsSequential
  rob.io.pcResponseFault        := pcService.io.responseFault
  pcService.io.xretTarget       := csr.io.xretTarget
  csr.io.xretTargetConsumed     := pcService.io.xretTargetConsumed

  // One registered redirect is broadcast to frontend, ROB, Rename and execution.
  rob.io.redirectIn                      := ctrlBlock.io.redirectOut
  rob.io.snapshotRestore                 := ctrlBlock.io.snapshotRestore
  rob.io.restoreDone                     := ctrlBlock.io.restoreDone
  rob.io.commitSafeNext                  := ctrlBlock.io.commitSafeNext
  rob.io.replaySafeNext                  := ctrlBlock.io.replaySafeNext
  rob.io.replayIdle                      := ctrlBlock.io.replayIdle
  ctrlBlock.io.robFlush                  := rob.io.flushOut
  ctrlBlock.io.robHead                   := rob.io.robDeqPtr
  ctrlBlock.io.robTail                   := rob.io.debug.enqPtr
  ctrlBlock.io.robRecovering             := rob.io.recovering
  ctrlBlock.io.robRestore                := rob.io.restore
  ctrlBlock.io.snapshotCapture           := rob.io.snapshotCapture
  io.frontend.redirect                   := ctrlBlock.io.frontendRedirect
  io.mem.commit                          <> rob.io.lsq
  rob.io.flushAccepted                   := ctrlBlock.io.robFlushAccepted
  ctrlBlock.io.robPreciseBoundaryPending := rob.io.preciseBoundaryPending
  rob.io.csr.interrupt                   := csr.io.interrupt
  rob.io.csr.wfiEvent                    := csr.io.wfiWake
  rob.io.csr.criticalErrorState          := false.B
  csr.io.trapRequest                     <> rob.io.csr.trapRequest
  rob.io.csr.trapResponse                <> csr.io.trapResponse
  csr.io.head                            := rob.io.nonSpecHead
  csr.io.platform                        := io.platform
  csr.io.retired                         := rob.io.csr.retiredInstr
  csr.io.fflags                          := rob.io.csr.fflags
  csr.io.dirtyFS                         := rob.io.csr.dirtyFS
  ctrlBlock.io.fromCSR                   := csr.io.decode
  ctrlBlock.io.disableFusion             := false.B
  ctrlBlock.io.singleStep                := false.B
  io.debug.csr                           := csr.io.state
  val nonSpec = Module(new NonSpecGate(params))
  nonSpec.io.head    := rob.io.nonSpecHead
  nonSpec.io.request <> io.mem.nonSpecRequest
  nonSpec.io.done    := io.mem.nonSpecDone
  nonSpec.io.flush   := ctrlBlock.io.redirectOut
  rob.io.nonSpecBusy := nonSpec.io.busy

  ctrlBlock.io.rabCommits := rob.io.rabCommits

  rob.io.enq.needAlloc                     := ctrlBlock.io.enqROB.needAlloc
  rob.io.enq.req                           := ctrlBlock.io.enqROB.req
  ctrlBlock.io.enqROB.canAcceptForDispatch := rob.io.enq.canAcceptForDispatch
  ctrlBlock.io.enqROB.isEmpty              := rob.io.enq.isEmpty

  // ---- Issue / DataPath ----
  val intSchd  = Module(new SchedulerArith(params, IssueParams.intScheduler, earlyFlush = true))
  val fpSchd   = Module(new SchedulerArith(params, IssueParams.fpScheduler, earlyFlush = true))
  val memSchd  = Module(new SchedulerMem(params, IssueParams.memScheduler, earlyFlush = true))
  val dataPath = Module(new DataPath(params, predecoded = true))
  val bypass   = Module(new BypassNetwork(params))
  val exuBlock = Module(new EXUBlock(params, exuModel, externalControl = true))
  exuBlock.io.fetchMode := fetchMode
  val wbDP = Module(new WBDataPath(params))

  val maintenance = Module(new MaintenanceAdapter(params))
  maintenance.io.head.bits  := rob.io.nonSpecHead.bits
  maintenance.io.head.valid := rob.io.maintenanceHeadReady
  io.mem.maintenanceRequest <> maintenance.io.request
  maintenance.io.response   <> io.mem.maintenanceResponse
  val control = exuBlock.io.control
  val isCSR   = !control.bits.controlIsFence.get
  csr.io.exec.valid                      := control.valid && isCSR
  csr.io.exec.bits.fromFull(control.bits.full)
  maintenance.io.in.valid                := control.valid && !isCSR
  maintenance.io.in.bits.robIdx          := control.bits.robIdx
  maintenance.io.in.bits.robUopIdx       := control.bits.robUopIdx
  maintenance.io.in.bits.op.get          := control.bits.op.get
  maintenance.io.in.bits.controlBody.get := control.bits.controlBody.get
  when(maintenance.io.in.valid && control.bits.robIdx === rob.io.nonSpecHead.bits) {
    assert(rob.io.maintenanceHeadReady === rob.io.nonSpecHead.valid, "maintenance depended on a fresh admission")
  }
  control.ready                          := Mux(isCSR, csr.io.exec.ready, maintenance.io.in.ready)
  exuBlock.io.controlResult.valid        := csr.io.result.valid || maintenance.io.result.valid
  exuBlock.io.controlResult.bits         := Mux(csr.io.result.valid, csr.io.result.bits, maintenance.io.result.bits)
  csr.io.result.ready                    := exuBlock.io.controlResult.ready
  maintenance.io.result.ready            := exuBlock.io.controlResult.ready && !csr.io.result.valid
  assert(!(csr.io.result.valid && maintenance.io.result.valid))

  // Retain only the identity of an accepted FENCE.I until its retirement redirect.
  val fencePending   = RegInit(false.B)
  val fenceRetired   = RegInit(false.B)
  val fenceOwner     = Reg(UInt(params.robIndexWidth.W))
  when(maintenance.io.request.fire && maintenance.io.request.bits.op.get === FenceOpType.fenceI) {
    assert(!fencePending, "only one FENCE.I transaction may be outstanding")
    fencePending := true.B
    fenceRetired := false.B
    fenceOwner   := maintenance.io.request.bits.robIdx
  }
  when(maintenance.io.result.fire && maintenance.io.result.bits.exceptionBits.orR) {
    fencePending := false.B
  }
  // Compare every possible retirement position before the commit mask arrives.
  val fencePositions = VecInit((0 until params.commitWidth).map { lane =>
    (rob.io.commits.base +% lane.U) === fenceOwner
  })
  val retiresFence   = (fencePositions.asUInt & rob.io.commits.commitValid.asUInt).orR
  when(fencePending && retiresFence)(fenceRetired := true.B)
  io.frontend.fencei := fencePending && fenceRetired && ctrlBlock.io.frontendRedirect.valid &&
    !ctrlBlock.io.frontendRedirect.bits.mispredict
  when(
    io.frontend.fencei || (fencePending && !fenceRetired && IssueUtils
      .flushByIndex(fenceOwner, ctrlBlock.io.redirectOut))
  ) {
    fencePending := false.B
    fenceRetired := false.B
  }

  rob.io.writeback                := wbDP.io.toROB
  ctrlBlock.io.branchRedirects(0) := wbDP.io.redirect
  wbDP.io.branchAccepted          := ctrlBlock.io.branchAccepted(0)
  pcService.io.fetchFault         := wbDP.io.fetchFault
  wbDP.io.fromLSUCompletion       := io.mem.completion

  require(params.loadPipelineWidth == IssueParams.loadEXUs.size)
  wbDP.io.fromLSU        := io.mem.loadResult
  memSchd.io.memFeedback := io.mem.feedback
  memSchd.io.loadWakeup  := io.mem.loadWakeup

  val schedulerPorts: Seq[(SchedulerIO, SchedulerParams)] = Seq(
    intSchd.io -> IssueParams.intScheduler,
    fpSchd.io  -> IssueParams.fpScheduler,
    memSchd.io -> IssueParams.memScheduler,
  )

  // A pending precise boundary suppresses the branch grant. Compare
  // the candidate tag before either final grant arrives. The hint never
  // drives recovery or changes the selected redirect.
  val nextFlush = Wire(Valid(new RenameRedirect(params)))
  nextFlush.valid            := ctrlBlock.io.robFlushAccepted || ctrlBlock.io.branchAccepted.head
  nextFlush.bits.robIdx      := Mux(rob.io.flushOut.valid, rob.io.flushOut.bits.robIdx, wbDP.io.redirect.bits.robIdx)
  nextFlush.bits.flushItself := rob.io.flushOut.valid && rob.io.flushOut.bits.flushItself
  when(rob.io.flushOut.valid) {
    assert(ctrlBlock.io.robFlushAccepted, "a precise boundary must own the next redirect")
  }
  Seq(intSchd.nextFlush, fpSchd.nextFlush, memSchd.nextFlush).foreach(_.get := nextFlush)
  val issueFlush = ctrlBlock.io.redirectOut
  // first/second encode dependency age; the current contract cancels speculative data at second.
  val loadCancel = io.mem.loadCancel
  io.mem.flush := issueFlush
  val loadResults = Module(new LoadResultBridge(params))
  loadResults.io.flush  := issueFlush
  loadResults.io.wakeup := io.mem.loadWakeup
  loadResults.io.cancel := loadCancel
  loadResults.io.result := io.mem.loadResult
  for ((schedulerIO, _) <- schedulerPorts) {
    schedulerIO.flush    := issueFlush
    schedulerIO.ldCancel := loadCancel
  }
  dataPath.io.ldCancel  := loadCancel
  dataPath.io.flush     := issueFlush
  exuBlock.io.flush     := issueFlush
  wbDP.io.flush         := issueFlush

  // ---- Dispatch -> Scheduler ----
  private var dpPort = 0
  for {
    (schedulerIO, sp) <- schedulerPorts
    p                 <- 0 until sp.dispatchEnqPorts
  } {
    schedulerIO.fromDispatch(p).valid        := ctrlBlock.io.toIssueQueues(dpPort).valid
    schedulerIO.fromDispatch(p).bits         := ctrlBlock.io.toIssueQueues(dpPort).bits
    ctrlBlock.io.toIssueQueues(dpPort).ready := schedulerIO.fromDispatch(p).ready
    dpPort += 1
  }
  require(dpPort == DispatchParams.iqEnqSum, "dispatch port accounting mismatch")

  // Valid entry counts per dequeue port, indexed by global exuIdx.
  ctrlBlock.io.iqValidNumVec := 0.U.asTypeOf(ctrlBlock.io.iqValidNumVec)
  private var iqEXUPort = 0
  for {
    (schedulerIO, sp) <- schedulerPorts
    iq                <- sp.iqs
    exu               <- iq.exus
  } {
    ctrlBlock.io.iqValidNumVec(exu.exuIdx) := schedulerIO.iqValidNumVec(exu.exuIdx)
    iqEXUPort += 1
  }
  require(iqEXUPort == IssueParams.nEXU, "IQ valid-count exu accounting mismatch")

  // IQ wakeup bus.
  // WakeupQueue owns the single broadcast register stage; distribute combinationally by EXU owner here.
  val wakeupOwner = schedulerPorts.flatMap { case (schedulerIO, sp) =>
    sp.exus.map(_.exuIdx -> schedulerIO)
  }.toMap
  require(wakeupOwner.size == IssueParams.nEXU, "each EXU must belong to exactly one scheduler")
  val wakeupRaw   = Wire(Vec(IssueParams.nEXU, Valid(new IQWakeUp(params))))
  for (e <- 0 until IssueParams.nEXU) {
    val w = wakeupOwner(e).wakeupOut(e)
    wakeupRaw(e).valid := w.valid
    wakeupRaw(e).bits  := w.bits
  }
  // Both MultiWakeupQueue and the separate LoadWakeupPipe check their
  // output register against this redirect before broadcast.
  val wakeupBus   = wakeupRaw
  for ((w, e) <- wakeupBus.zipWithIndex) {
    if (!IssueParams.zeroLatencySources.contains(e)) {
      assert(!w.valid || !w.bits.is0Lat, "nonzero producer emitted an immediate wakeup")
    }
    when(w.valid) {
      assert(!IssueUtils.flushByIndex(w.bits.robIdx, issueFlush), "flushed producer reached the wakeup bus")
    }
  }
  for ((schedulerIO, _) <- schedulerPorts) {
    schedulerIO.wakeupIn := wakeupBus
  }

  // Wakeup and writeback to Dispatch.
  val dispatchWakeup = Wire(new IQWakeUpVec(params))
  dispatchWakeup         := 0.U.asTypeOf(dispatchWakeup)
  for ((exuIdx, k) <- IssueParams.intWakeUpEXUIdx.zipWithIndex) {
    val w = wakeupBus(exuIdx)
    dispatchWakeup.wakeUpInt(k).valid               := w.valid
    dispatchWakeup.wakeUpInt(k).bits.rfWen          := w.bits.intWen
    dispatchWakeup.wakeUpInt(k).bits.fpWen          := w.bits.fpWen
    dispatchWakeup.wakeUpInt(k).bits.pdest          := w.bits.pdest
    dispatchWakeup.wakeUpInt(k).bits.is0Lat         := w.bits.is0Lat
    dispatchWakeup.wakeUpInt(k).bits.loadDependency := w.bits.loadDependency
  }
  for ((exuIdx, k) <- IssueParams.fpWakeUpEXUIdx.zipWithIndex) {
    val w = wakeupBus(exuIdx)
    dispatchWakeup.wakeUpFP(k).valid               := w.valid
    dispatchWakeup.wakeUpFP(k).bits.rfWen          := w.bits.intWen
    dispatchWakeup.wakeUpFP(k).bits.fpWen          := w.bits.fpWen
    dispatchWakeup.wakeUpFP(k).bits.pdest          := w.bits.pdest
    dispatchWakeup.wakeUpFP(k).bits.is0Lat         := w.bits.is0Lat
    dispatchWakeup.wakeUpFP(k).bits.loadDependency := w.bits.loadDependency
  }
  for ((exuIdx, lane) <- IssueParams.memWakeUpEXUIdx.zipWithIndex) {
    val w   = wakeupBus(exuIdx)
    val out = dispatchWakeup.wakeUpMem(lane)
    out.valid               := w.valid
    out.bits.rfWen          := w.bits.intWen
    out.bits.fpWen          := false.B
    out.bits.pdest          := w.bits.pdest
    out.bits.is0Lat         := false.B
    out.bits.loadDependency := w.bits.loadDependency
  }
  ctrlBlock.io.wakeUpAll := dispatchWakeup

  for ((schedulerIO, _) <- schedulerPorts) {
    for (k <- 0 until IssueParams.nIntWB) {
      schedulerIO.writeBackWakeup(k).valid       := wbDP.io.toIntRF(k).wen
      schedulerIO.writeBackWakeup(k).bits.intWen := true.B
      schedulerIO.writeBackWakeup(k).bits.fpWen  := false.B
      schedulerIO.writeBackWakeup(k).bits.pdest  := wbDP.io.toIntRF(k).addr
    }
    for (k <- 0 until IssueParams.nFPWB) {
      val port = IssueParams.nIntWB + k
      schedulerIO.writeBackWakeup(port).valid       := wbDP.io.toFPRF(k).wen
      schedulerIO.writeBackWakeup(port).bits.intWen := false.B
      schedulerIO.writeBackWakeup(port).bits.fpWen  := true.B
      schedulerIO.writeBackWakeup(port).bits.pdest  := wbDP.io.toFPRF(k).addr
    }
  }

  for (k <- 0 until DispatchParams.nIntWB) {
    ctrlBlock.io.wbPregsInt(k).valid := wbDP.io.toIntRF(k).wen
    ctrlBlock.io.wbPregsInt(k).bits  := wbDP.io.toIntRF(k).addr
  }
  for (k <- 0 until DispatchParams.nFPWB) {
    ctrlBlock.io.wbPregsFP(k).valid := wbDP.io.toFPRF(k).wen
    ctrlBlock.io.wbPregsFP(k).bits  := wbDP.io.toFPRF(k).addr
  }

  ctrlBlock.io.data0CancelToDispatch := dataPath.io.data0CancelToDispatch
  if (params.enableRegCache) {
    ctrlBlock.io.rcFill.get := dataPath.io.rcFill.get
    dataPath.io.rcAlloc.get := ctrlBlock.io.rcAlloc.get
  }
  ctrlBlock.io.ldCancel              := loadCancel

  // ---- Scheduler <-> DataPath ----
  for ((schedulerIO, sp) <- schedulerPorts) {
    schedulerIO.fromDataPath    := dataPath.io.toIQ
    // Only a latency-zero notification reaches a consumer in Data0.
    // The producing IQ still receives every response, regardless of latency.
    for (e <- 0 until IssueParams.nEXU if !IssueParams.zeroLatencySources.contains(e)) {
      schedulerIO.fromDataPath.data0Cancel(e) := false.B
    }
    schedulerIO.wbBusyTableRead := 0.U.asTypeOf(schedulerIO.wbBusyTableRead)
    sp.deqEXUIdx.zipWithIndex.foreach { case (e, k) =>
      dataPath.io.hints.get(e)        := schedulerIO.hints(k)
      dataPath.io.fromIQ(e).valid     := schedulerIO.deq(k).valid
      dataPath.io.fromIQ(e).bits      := schedulerIO.deq(k).bits
      schedulerIO.deq(k).ready        := dataPath.io.fromIQ(e).ready
      schedulerIO.wbBusyTableRead(e)  := dataPath.io.wbBusyTableRead(e)
      dataPath.io.wbBusyTableWrite(e) := schedulerIO.wbBusyTableWrite(e)
    }
  }

  // ---- DataPath -> BypassNetwork -> bypassNetwork2Exu -> EXU ----
  val exuPipe =
    Seq.tabulate(IssueParams.nEXU)(e => Module(new EXUInputPipe(params, IssueParams.exuByIndex(e))))
  bypass.io.frm                                             := csr.io.state.unprivileged.fcsr(
    CSRField.FCSR.FRMHi,
    CSRField.FCSR.FRMLo,
  )
  exuPipe(IssueParams.uncertainOwner.exuIdx).io.uncertainIn <> bypass.io.uncertainToEXU
  for (e <- 0 until IssueParams.nEXU) {
    bypass.io.fromDataPath(e).valid      := dataPath.io.toBypassNetwork(e).valid
    bypass.io.fromDataPath(e).bits       := dataPath.io.toBypassNetwork(e).bits
    dataPath.io.toBypassNetwork(e).ready := bypass.io.fromDataPath(e).ready

    exuPipe(e).io.flush      := issueFlush
    exuPipe(e).io.in.valid   := bypass.io.toEXU(e).valid
    exuPipe(e).io.in.bits    := bypass.io.toEXU(e).bits
    bypass.io.toEXU(e).ready := exuPipe(e).io.in.ready

    val memPort = IssueParams.memEXUs.indexWhere(_.exuIdx == e)
    if (memPort >= 0) {
      io.mem.request(memPort) <> exuPipe(e).io.out
      exuBlock.io.in(e).valid := false.B
      exuBlock.io.in(e).bits  := 0.U.asTypeOf(exuBlock.io.in(e).bits)
    } else {
      exuBlock.io.in(e) <> exuPipe(e).io.out
    }
    exuBlock.io.outReady(e) := wbDP.io.fromEXUReady(e)
  }
  for ((schedulerIO, _) <- schedulerPorts) {
    schedulerIO.exuBusy := VecInit(
      (0 until IssueParams.nEXU).map(e => exuBlock.io.uncertainBusy(e) | exuPipe(e).io.uncertainBusy)
    )
  }
  exuBlock.io.uncertainIn                                   <> exuPipe(IssueParams.uncertainOwner.exuIdx).io.uncertainOut
  wbDP.io.fromUncertain                                     <> exuBlock.io.uncertainOut
  if (params.enableRegCache) bypass.io.rcData.get           := dataPath.io.rcData.get
  for (e <- 0 until IssueParams.nEXU) {
    bypass.io.fromEXU(e).valid := exuBlock.io.out(e).valid
    bypass.io.fromEXU(e).bits  := exuBlock.io.out(e).bits.data(0)
  }
  for ((exu, lane) <- IssueParams.loadEXUs.zipWithIndex) {
    bypass.io.fromEXU(exu.exuIdx).valid := loadResults.io.forward(lane).valid
    bypass.io.fromEXU(exu.exuIdx).bits  := loadResults.io.forward(lane).bits
  }

  // ---- EXU -> WBDataPath ----
  wbDP.io.fromEXU           := exuBlock.io.out
  dataPath.io.intSelect.get := wbDP.io.intSelect
  dataPath.io.intWriteBack  := wbDP.io.toIntRF
  dataPath.io.fpWriteBack   := wbDP.io.toFPRF

  pcService.io.read <> dataPath.io.pcRead
  pcService.io.bju  <> dataPath.io.bjuPCRead

  // Dispatch's shadow LSQ allocator owns indices; memory returns only commit/cancel release counts.
  ctrlBlock.io.fromMem := io.mem.release
  io.mem.lsqEnq.req    := ctrlBlock.io.lsqEnq.req

  // ---- debug mirrors ----
  io.debug.t1Valid             := ctrlBlock.io.debug.t1Valid
  io.debug.renameInValid       := ctrlBlock.io.debug.renameInValid
  io.debug.renameInReady       := ctrlBlock.io.debug.renameInReady
  io.debug.renameIn            := ctrlBlock.io.debug.renameIn
  io.debug.intRAT              := ctrlBlock.io.debug.intRAT
  io.debug.fpRAT               := ctrlBlock.io.debug.fpRAT
  io.debug.fusionInfo          := ctrlBlock.io.debug.fusionInfo
  io.debug.dispatch            := ctrlBlock.io.debug.dispatch
  io.debug.trapInstInfo        := ctrlBlock.io.trapInstInfo
  io.debug.datapathPerf        := dataPath.io.perf
  for {
    (schedulerIO, sp) <- schedulerPorts
    (q, i)            <- sp.iqs.zipWithIndex
  } {
    io.debug.issuePerf(IssueParams.allIQs.indexOf(q)) := schedulerIO.perf(i)
  }
  io.debug.redirectIsInterrupt := ctrlBlock.io.redirectIsInterrupt
  io.debug.rob                 := rob.io.debug
  io.debug.robCommits          := rob.io.commits
  io.mmuContext.foreach(_ := csr.io.mmuContext)
  val ftqCommit = Module(new ansercore.backend.rob.ROBFTQCommit)
  ftqCommit.io.retired.valid   := rob.io.commits.commitValid.asUInt.orR
  val lastCommit = PriorityMux(rob.io.commits.commitValid.zip(rob.io.commits.info).reverse)
  io.simProbe.foreach { probe =>
    probe.branchAccepted := wbDP.io.redirect.valid && wbDP.io.branchAccepted
    probe.restore        := rob.io.restore
    probe.restoreDone    := rob.io.restoreDone
    for ((event, pipe) <- probe.exuFire.zip(exuPipe)) {
      event.valid          := pipe.io.out.fire
      event.bits.robIdx    := pipe.io.out.bits.robIdx
      event.bits.robUopIdx := pipe.io.out.bits.robUopIdx
    }
    probe.rab            := rob.io.rabCommits
    probe.rabPending     := rob.io.debug.rabPending
  }
  if (enableMonitor) {
    val probe = Wire(new BackendSimProbe(params))
    probe.intWrites                    := wbDP.io.toIntRF
    probe.rab                          := rob.io.rabCommits
    probe.rabPending                   := rob.io.debug.rabPending
    probe.retiredDests                 := rob.io.commits.info
      .zip(rob.io.commits.commitValid)
      .map { case (info, valid) => Mux(valid, info.realDestSize, 0.U) }
      .reduce(_ +& _)
    probe.trap.valid                   := rob.io.csr.trapRequest.fire
    probe.trap.bits                    := rob.io.csr.trapRequest.bits
    probe.pendingPtr                   := io.mem.commit.pendingPtr.toUInt
    probe.retirePCValid                := rob.io.commits.commitValid.asUInt.orR
    probe.retirePC                     := pcService.io.debugPC
    probe.redirect                     := io.frontend.redirect
    probe.fenceI                       := io.frontend.fencei
    pcService.io.debugRead.valid       := rob.io.commits.commitValid.asUInt.orR
    pcService.io.debugRead.bits.ptr    := lastCommit.ftqPtr
    pcService.io.debugRead.bits.offset := lastCommit.ftqOffset
    // A simultaneous functional query always owns the shared FTQ port.
    val query     = rob.io.pcQuery
    val pcMatches = !query.valid || (query.bits.ftqPtr.asUInt === lastCommit.ftqPtr.asUInt &&
      query.bits.ftqOffset === lastCommit.ftqOffset)
    monitor.SimMonitor.attach(io.debug, probe, rob.io.csr.retiredInstr, pcMatches)
  }
  ftqCommit.io.retired.bits.ptr := lastCommit.ftqPtr
  ftqCommit.io.retired.bits.offset := lastCommit.ftqOffset
  ftqCommit.io.defer               := rob.io.pcQuery.valid && rob.io.pcQuery.bits.successor
  ftqCommit.io.redirect            := ctrlBlock.io.frontendRedirect
  io.frontend.commit               := ftqCommit.io.commit

  for (port <- 0 until DispatchParams.iqEnqSum) {
    io.debug.iqEnq(port).valid := ctrlBlock.io.toIssueQueues(port).valid
    io.debug.iqEnq(port).bits  := ctrlBlock.io.toIssueQueues(port).bits
  }
}
