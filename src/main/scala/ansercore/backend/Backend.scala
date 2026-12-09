/* AnserCore backend composition root (design section 4.1). CtrlBlock contains Decode, the T1 holding stage, Rename
 * and Dispatch; CSR, ROB, IQ, Scheduler and DataPath connect internally, while the LSU uses the mem interface.
 * External ports carry frontend instructions and redirects, platform interrupts, time, boot PC and memory
 * protocols. Commit and scheduling feedback stay internal; debug views expose state for tests. Csr handles real
 * CSR instructions and precise traps, and ROB retirement boundaries produce redirects. Memory and maintenance
 * operations use mem permission/completion handshakes; ordinary arithmetic EXUs remain bring-up stubs.
 */
package ansercore.backend

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.mem._
import ansercore.backend.datapath._
import ansercore.backend.dispatch._
import ansercore.backend.exu.ExuBlockStub
import ansercore.backend.exu.csr._
import ansercore.backend.issue._
import ansercore.backend.rename._
import ansercore.backend.rob.{Rob, RobCommitIO, RobDebugIO, RobFlushInfo, RobParams}

/** Backend debug view for bring-up; excluded from functional handshakes. */
class BackendDebugIO(override val params: BundleParams = BundleParams()) extends CtrlBlockDebugIO(params) {

  /** Internal CSR trap bus; mirrored for bring-up. */
  val trapInstInfo = Output(Valid(new TrapInstInfo(params)))

  /** Dispatch-to-IQ debug view; the actual IQ consumes ready. */
  val iqEnq = Output(Vec(DispatchParams.IQEnqSum, Valid(new ansercore.backend.issue.ScheduleRequest(params))))

  /** Read-only DataPath performance counters. */
  val issuePerf    = MixedVec(IssueParams.allIQs.map(new IssueQueuePerf(_)))
  val datapathPerf = Output(new DataPathPerf(params))
  val csr          = Output(new CsrState)
  val rob          = Output(new RobDebugIO(params, RobParams.from(params)))
  val robCommits   = Output(new RobCommitIO(params, RobParams.from(params)))
}

class FtqCommitInfo(val params: BundleParams) extends Bundle {
  val ftqPtr    = new FtqPtr(params)
  val ftqOffset = UInt(params.ftqOffsetWidth.W)
}

/** Backend frontend and LSU protocol ports; external harnesses supply test stubs. */
class BackendIO(val params: BundleParams = BundleParams()) extends Bundle {
  // Frontend -> backend.
  val in = Vec(params.renameWidth, Flipped(Decoupled(new StaticInst(params))))

  val ftqPublish    = Flipped(Decoupled(new FtqBlock(params)))
  val ftqRestartPtr = Output(Valid(new FtqPtr(params)))

  // Backend -> frontend.
  val stallReason      = Output(new RenameStallReason)
  val frontendRedirect = Output(Valid(new RobFlushInfo(params)))
  val ftqCommit        = Output(Valid(new FtqCommitInfo(params)))

  val platform = Input(new CsrPlatformIO)
  val bootPc   = Input(Valid(UInt(params.pcWidth.W)))
  val mem      = new BackendMemIO(params)
  val debug    = Output(new BackendDebugIO(params))
}

class Backend(val params: BundleParams = BundleParams(), val csrParams: CsrParams = CsrParams()) extends Module {
  val io = IO(new BackendIO(params))

  val ctrlBlock = Module(new CtrlBlock(params))

  // ---- frontend interface ----
  for (lane <- 0 until params.renameWidth) {
    ctrlBlock.io.in(lane).valid := io.in(lane).valid
    ctrlBlock.io.in(lane).bits  := io.in(lane).bits
    io.in(lane).ready           := ctrlBlock.io.in(lane).ready
  }
  io.stallReason := ctrlBlock.io.stallReason

  // ---- internal backend modules ----
  val pcService = Module(new PcTargetMem(params))
  pcService.io.publish  <> io.ftqPublish
  pcService.io.redirect := ctrlBlock.io.frontendRedirect
  io.ftqRestartPtr      := pcService.io.restart
  val csr = Module(new Csr(params, csrParams))
  val rob = Module(
    new Rob(
      params,
      writebackPorts    = IssueParams.nCompletion,
      writebackTopology = Some(ansercore.backend.rob.RobWbTopology.backend),
    )
  )

  pcService.io.retire       := rob.io.pcQuery
  rob.io.pcResponse         := pcService.io.response
  pcService.io.xretTarget   := csr.io.xretTarget
  csr.io.xretTargetConsumed := pcService.io.xretTargetConsumed

  // One registered redirect is broadcast to frontend, ROB, Rename and execution.
  rob.io.redirectIn                      := ctrlBlock.io.redirectOut
  rob.io.snapshotRestore                 := ctrlBlock.io.snapshotRestore
  rob.io.restoreDone                     := ctrlBlock.io.restoreDone
  rob.io.walkApplied                     := ctrlBlock.io.walkApplied
  ctrlBlock.io.robFlush                  := rob.io.flushOut
  ctrlBlock.io.robHead                   := rob.io.robDeqPtr
  ctrlBlock.io.robTail                   := rob.io.debug.enqPtr
  ctrlBlock.io.robRecovering             := rob.io.recovering
  ctrlBlock.io.robRestore                := rob.io.restore
  ctrlBlock.io.snapshotCapture           := rob.io.snapshotCapture
  io.frontendRedirect                    := ctrlBlock.io.frontendRedirect
  io.mem.commit                          <> rob.io.lsq
  rob.io.bootPc                          := io.bootPc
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
  csr.io.dirtyFs                         := rob.io.csr.dirtyFs
  ctrlBlock.io.fromCsr                   := csr.io.decode
  ctrlBlock.io.disableFusion             := false.B
  ctrlBlock.io.singleStep                := false.B
  io.debug.csr                           := csr.io.state
  val nonSpec = Module(new AnsNonSpecGate(params))
  nonSpec.io.head    := rob.io.nonSpecHead
  nonSpec.io.request <> io.mem.nonSpecRequest
  nonSpec.io.done    := io.mem.nonSpecDone
  nonSpec.io.flush   := ctrlBlock.io.redirectOut
  rob.io.nonSpecBusy := nonSpec.io.busy

  ctrlBlock.io.rabCommits := rob.io.rabCommits

  rob.io.enq.needAlloc                     := ctrlBlock.io.enqRob.needAlloc
  rob.io.enq.req                           := ctrlBlock.io.enqRob.req
  ctrlBlock.io.enqRob.canAcceptForDispatch := rob.io.enq.canAcceptForDispatch
  ctrlBlock.io.enqRob.isEmpty              := rob.io.enq.isEmpty

  // ---- Issue / DataPath ----
  val intSchd  = Module(new SchedulerArith(params, IssueParams.intScheduler))
  val fpSchd   = Module(new SchedulerArith(params, IssueParams.fpScheduler))
  val memSchd  = Module(new SchedulerMem(params, IssueParams.memScheduler))
  val dataPath = Module(new DataPath(params))
  val bypass   = Module(new BypassNetwork(params))
  val exuBlock = Module(new ExuBlockStub(params, externalControl = true))
  val wbDp     = Module(new WbDataPath(params))

  val maintenance = Module(new AnsMaintenanceAdapter(params))
  maintenance.io.head       := rob.io.nonSpecHead
  io.mem.maintenanceRequest <> maintenance.io.request
  maintenance.io.response   <> io.mem.maintenanceResponse
  val control = exuBlock.io.control
  val isCsr   = !control.bits.controlIsFence.get
  csr.io.exec.valid                      := control.valid && isCsr
  csr.io.exec.bits.fromFull(control.bits.full)
  maintenance.io.in.valid                := control.valid && !isCsr
  maintenance.io.in.bits.robIdx          := control.bits.robIdx
  maintenance.io.in.bits.robUopIdx       := control.bits.robUopIdx
  maintenance.io.in.bits.op.get          := control.bits.op.get
  maintenance.io.in.bits.controlBody.get := control.bits.controlBody.get
  control.ready                          := Mux(isCsr, csr.io.exec.ready, maintenance.io.in.ready)
  exuBlock.io.controlResult.valid        := csr.io.result.valid || maintenance.io.result.valid
  exuBlock.io.controlResult.bits         := Mux(csr.io.result.valid, csr.io.result.bits, maintenance.io.result.bits)
  csr.io.result.ready                    := exuBlock.io.controlResult.ready
  maintenance.io.result.ready            := exuBlock.io.controlResult.ready && !csr.io.result.valid
  assert(!(csr.io.result.valid && maintenance.io.result.valid))

  rob.io.writeback                := wbDp.io.toRob
  ctrlBlock.io.branchRedirects(0) := wbDp.io.redirect
  wbDp.io.branchAccepted          := ctrlBlock.io.branchAccepted(0)
  wbDp.io.fromLsuCompletion       := io.mem.completion

  require(params.loadPipelineWidth == IssueParams.loadExus.size)
  wbDp.io.fromLsu        := io.mem.loadResult
  memSchd.io.memFeedback := io.mem.feedback
  memSchd.io.loadWakeup  := io.mem.loadWakeup

  val schedulerPorts: Seq[(SchedulerIO, SchedulerParams)] = Seq(
    intSchd.io -> IssueParams.intScheduler,
    fpSchd.io  -> IssueParams.fpScheduler,
    memSchd.io -> IssueParams.memScheduler,
  )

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
  wbDp.io.flush         := issueFlush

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
  require(dpPort == DispatchParams.IQEnqSum, "dispatch port accounting mismatch")

  // Valid entry counts per dequeue port, indexed by global exuIdx.
  ctrlBlock.io.IQValidNumVec := 0.U.asTypeOf(ctrlBlock.io.IQValidNumVec)
  private var iqExuPort = 0
  for {
    (schedulerIO, sp) <- schedulerPorts
    iq                <- sp.iqs
    exu               <- iq.exus
  } {
    ctrlBlock.io.IQValidNumVec(exu.exuIdx) := schedulerIO.IQValidNumVec(exu.exuIdx)
    iqExuPort += 1
  }
  require(iqExuPort == IssueParams.nExu, "IQ valid-count exu accounting mismatch")

  // IQ wakeup bus.
  // WakeupQueue owns the single broadcast register stage; distribute combinationally by EXU owner here.
  val wakeupOwner = schedulerPorts.flatMap { case (schedulerIO, sp) =>
    sp.exus.map(_.exuIdx -> schedulerIO)
  }.toMap
  require(wakeupOwner.size == IssueParams.nExu, "each EXU must belong to exactly one scheduler")
  val wakeupRaw   = Wire(Vec(IssueParams.nExu, Valid(new IqWakeUp(params))))
  for (e <- 0 until IssueParams.nExu) {
    val w = wakeupOwner(e).wakeupOut(e)
    wakeupRaw(e).valid := w.valid
    wakeupRaw(e).bits  := w.bits
  }
  val wakeupGated = Wire(Vec(IssueParams.nExu, Valid(new IqWakeUp(params))))
  for (e <- 0 until IssueParams.nExu) {
    wakeupGated(e).valid := wakeupRaw(e).valid && !IssueUtils.needFlush(wakeupRaw(e).bits.robIdx, issueFlush)
    wakeupGated(e).bits  := wakeupRaw(e).bits
  }
  val wakeupBus   = wakeupGated
  for ((schedulerIO, _) <- schedulerPorts) {
    schedulerIO.wakeupIn := wakeupBus
  }

  // Wakeup and writeback to Dispatch.
  val dispatchWakeup = Wire(new IQWakeUpVec(params))
  dispatchWakeup         := 0.U.asTypeOf(dispatchWakeup)
  for ((exuIdx, k) <- IssueParams.intWakeUpExuIdx.zipWithIndex) {
    val w = wakeupBus(exuIdx)
    dispatchWakeup.wakeUpInt(k).valid               := w.valid
    dispatchWakeup.wakeUpInt(k).bits.rfWen          := w.bits.intWen
    dispatchWakeup.wakeUpInt(k).bits.fpWen          := w.bits.fpWen
    dispatchWakeup.wakeUpInt(k).bits.pdest          := w.bits.pdest
    dispatchWakeup.wakeUpInt(k).bits.is0Lat         := w.bits.is0Lat
    dispatchWakeup.wakeUpInt(k).bits.loadDependency := w.bits.loadDependency
  }
  for ((exuIdx, k) <- IssueParams.fpWakeUpExuIdx.zipWithIndex) {
    val w = wakeupBus(exuIdx)
    dispatchWakeup.wakeUpFp(k).valid               := w.valid
    dispatchWakeup.wakeUpFp(k).bits.rfWen          := w.bits.intWen
    dispatchWakeup.wakeUpFp(k).bits.fpWen          := w.bits.fpWen
    dispatchWakeup.wakeUpFp(k).bits.pdest          := w.bits.pdest
    dispatchWakeup.wakeUpFp(k).bits.is0Lat         := w.bits.is0Lat
    dispatchWakeup.wakeUpFp(k).bits.loadDependency := w.bits.loadDependency
  }
  for ((exuIdx, lane) <- IssueParams.memWakeUpExuIdx.zipWithIndex) {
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
    for (k <- 0 until IssueParams.nIntWb) {
      schedulerIO.writeBackWakeup(k).valid       := wbDp.io.toIntRf(k).wen
      schedulerIO.writeBackWakeup(k).bits.intWen := true.B
      schedulerIO.writeBackWakeup(k).bits.fpWen  := false.B
      schedulerIO.writeBackWakeup(k).bits.pdest  := wbDp.io.toIntRf(k).addr
    }
    for (k <- 0 until IssueParams.nFpWb) {
      val port = IssueParams.nIntWb + k
      schedulerIO.writeBackWakeup(port).valid       := wbDp.io.toFpRf(k).wen
      schedulerIO.writeBackWakeup(port).bits.intWen := false.B
      schedulerIO.writeBackWakeup(port).bits.fpWen  := true.B
      schedulerIO.writeBackWakeup(port).bits.pdest  := wbDp.io.toFpRf(k).addr
    }
  }

  for (k <- 0 until DispatchParams.nIntWb) {
    ctrlBlock.io.wbPregsInt(k).valid := wbDp.io.toIntRf(k).wen
    ctrlBlock.io.wbPregsInt(k).bits  := wbDp.io.toIntRf(k).addr
  }
  for (k <- 0 until DispatchParams.nFpWb) {
    ctrlBlock.io.wbPregsFp(k).valid := wbDp.io.toFpRf(k).wen
    ctrlBlock.io.wbPregsFp(k).bits  := wbDp.io.toFpRf(k).addr
  }

  ctrlBlock.io.data0CancelToDispatch := dataPath.io.data0CancelToDispatch
  if (params.enableRegCache) {
    ctrlBlock.io.rcFill.get := dataPath.io.rcFill.get
    dataPath.io.rcAlloc.get := ctrlBlock.io.rcAlloc.get
  }
  ctrlBlock.io.ldCancel              := loadCancel

  // ---- Scheduler <-> DataPath ----
  for ((schedulerIO, sp) <- schedulerPorts) {
    schedulerIO.fromDataPath    := dataPath.io.toIq
    schedulerIO.wbBusyTableRead := 0.U.asTypeOf(schedulerIO.wbBusyTableRead)
    sp.deqExuIdx.zipWithIndex.foreach { case (e, k) =>
      dataPath.io.fromIQ(e).valid     := schedulerIO.deq(k).valid
      dataPath.io.fromIQ(e).bits      := schedulerIO.deq(k).bits
      schedulerIO.deq(k).ready        := dataPath.io.fromIQ(e).ready
      schedulerIO.wbBusyTableRead(e)  := dataPath.io.wbBusyTableRead(e)
      dataPath.io.wbBusyTableWrite(e) := schedulerIO.wbBusyTableWrite(e)
    }
  }

  // ---- DataPath -> BypassNetwork -> bypassNetwork2Exu -> EXU ----
  val exuPipe =
    Seq.tabulate(IssueParams.nExu)(e => Module(new ExuInputPipe(params, IssueParams.exuByIndex(e))))
  bypass.io.frm                                             := csr.io.state.unprivileged.fcsr(
    CsrField.Fcsr.FrmHi,
    CsrField.Fcsr.FrmLo,
  )
  exuPipe(IssueParams.uncertainOwner.exuIdx).io.uncertainIn <> bypass.io.uncertainToExu
  for (e <- 0 until IssueParams.nExu) {
    bypass.io.fromDataPath(e).valid      := dataPath.io.toBypassNetwork(e).valid
    bypass.io.fromDataPath(e).bits       := dataPath.io.toBypassNetwork(e).bits
    dataPath.io.toBypassNetwork(e).ready := bypass.io.fromDataPath(e).ready

    exuPipe(e).io.flush      := issueFlush
    exuPipe(e).io.in.valid   := bypass.io.toExu(e).valid
    exuPipe(e).io.in.bits    := bypass.io.toExu(e).bits
    bypass.io.toExu(e).ready := exuPipe(e).io.in.ready

    val memPort = IssueParams.memExus.indexWhere(_.exuIdx == e)
    if (memPort >= 0) {
      io.mem.request(memPort) <> exuPipe(e).io.out
      exuBlock.io.in(e).valid := false.B
      exuBlock.io.in(e).bits  := 0.U.asTypeOf(exuBlock.io.in(e).bits)
    } else {
      exuBlock.io.in(e) <> exuPipe(e).io.out
    }
    exuBlock.io.outReady(e) := wbDp.io.fromExuReady(e)
  }
  for ((schedulerIO, _) <- schedulerPorts) {
    schedulerIO.exuBusy := VecInit(
      (0 until IssueParams.nExu).map(e => exuBlock.io.uncertainBusy(e) | exuPipe(e).io.uncertainBusy)
    )
  }
  exuBlock.io.uncertainIn                                   <> exuPipe(IssueParams.uncertainOwner.exuIdx).io.uncertainOut
  wbDp.io.fromUncertain                                     <> exuBlock.io.uncertainOut
  if (params.enableRegCache) bypass.io.rcData.get           := dataPath.io.rcData.get
  for (e <- 0 until IssueParams.nExu) {
    bypass.io.fromExu(e).valid := exuBlock.io.out(e).valid
    bypass.io.fromExu(e).bits  := exuBlock.io.out(e).bits.data(0)
  }
  for ((exu, lane) <- IssueParams.loadExus.zipWithIndex) {
    bypass.io.fromExu(exu.exuIdx).valid := loadResults.io.forward(lane).valid
    bypass.io.fromExu(exu.exuIdx).bits  := loadResults.io.forward(lane).bits
  }

  // ---- EXU -> WbDataPath ----
  wbDp.io.fromExu          := exuBlock.io.out
  dataPath.io.intWriteBack := wbDp.io.toIntRf
  dataPath.io.fpWriteBack  := wbDp.io.toFpRf

  pcService.io.read <> dataPath.io.pcRead
  pcService.io.bju  <> dataPath.io.bjuPcRead

  // Dispatch's shadow LSQ allocator owns indices; memory returns only commit/cancel release counts.
  ctrlBlock.io.fromMem := io.mem.release
  io.mem.lsqEnq.req    := ctrlBlock.io.lsqEnq.req

  // ---- debug mirrors ----
  io.debug.t1Valid       := ctrlBlock.io.debug.t1Valid
  io.debug.renameInValid := ctrlBlock.io.debug.renameInValid
  io.debug.renameInReady := ctrlBlock.io.debug.renameInReady
  io.debug.renameIn      := ctrlBlock.io.debug.renameIn
  io.debug.intRat        := ctrlBlock.io.debug.intRat
  io.debug.fpRat         := ctrlBlock.io.debug.fpRat
  io.debug.fusionInfo    := ctrlBlock.io.debug.fusionInfo
  io.debug.dispatch      := ctrlBlock.io.debug.dispatch
  io.debug.trapInstInfo  := ctrlBlock.io.trapInstInfo
  io.debug.datapathPerf  := dataPath.io.perf
  for {
    (schedulerIO, sp) <- schedulerPorts
    (q, i)            <- sp.iqs.zipWithIndex
  } {
    io.debug.issuePerf(IssueParams.allIQs.indexOf(q)) := schedulerIO.perf(i)
  }
  io.debug.rob           := rob.io.debug
  io.debug.robCommits    := rob.io.commits
  io.ftqCommit.valid     := rob.io.commits.commitValid.asUInt.orR
  val lastCommit = PriorityMux(rob.io.commits.commitValid.zip(rob.io.commits.info).reverse)
  io.ftqCommit.bits.ftqPtr    := lastCommit.ftqPtr
  io.ftqCommit.bits.ftqOffset := lastCommit.ftqOffset

  for (port <- 0 until DispatchParams.IQEnqSum) {
    io.debug.iqEnq(port).valid := ctrlBlock.io.toIssueQueues(port).valid
    io.debug.iqEnq(port).bits  := ctrlBlock.io.toIssueQueues(port).bits
  }
}
