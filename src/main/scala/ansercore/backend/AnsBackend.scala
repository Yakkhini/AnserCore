/* AnserCore backend top level，对应设计文档 §4.1 的 Backend 子图。
 *
 * Backend 是后端的组合根：CtrlBlock（Decode -> T1 -> Rename -> Dispatch）以及未来的
 * CSR / ROB / LSQ / IQ / Scheduler / DataPath / MemBlock 都在其内部连接。对外的端口只有
 * 前端接口（指令输入、stall/redirect）和未来的访存接口；ROB 提交、CSR 状态、调度反馈等
 * 都属于后端内部总线，不再出现在 AnsBackendIO 中。
 *
 * 当前 CtrlBlock（内含 Dispatch）已存在；CSR 仍使用 `AnsCsrStub`，ROB 已接入
 * `AnsRob` 的提交与恢复路径；LSU 通过 mem 接口连接；CSR 状态仍使用占位输入。
 */
package ansercore.backend

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.mem._
import ansercore.backend.datapath._
import ansercore.backend.dispatch._
import ansercore.backend.exu.AnsExuBlockStub
import ansercore.backend.exu.csr.AnsCsrStub
import ansercore.backend.issue._
import ansercore.backend.rename._
import ansercore.backend.rob.{AnsRob, AnsRobCommitIO, AnsRobDebugIO, AnsRobFlushInfo, AnsRobParams}

/** Backend 调试镜像；只用于 bring-up，不参与功能握手。 */
class AnsBackendDebugIO(override val params: BundleParams = BundleParams()) extends AnsCtrlBlockDebugIO(params) {

  /** Internal CSR trap bus; mirrored for bring-up. */
  val trapInstInfo = Output(Valid(new TrapInstInfo(params)))

  /** Dispatch -> IQ 的调试镜像；真实 IQ 实现后由 IQ 消费 ready。 */
  val iqEnq = Output(Vec(AnsDispatchParams.IQEnqSum, Valid(new DynInst(params))))

  /** DataPath 只读性能计数器。 */
  val datapathPerf = Output(new AnsDataPathPerf(params))
  val rob          = Output(new AnsRobDebugIO(params, AnsRobParams.from(params)))
  val robCommits   = Output(new AnsRobCommitIO(params, AnsRobParams.from(params)))
}

class FtqCommitInfo(val params: BundleParams) extends Bundle {
  val ftqPtr    = new FtqPtr(params)
  val ftqOffset = UInt(params.ftqOffsetWidth.W)
}

/** Backend 对外端口：前端与正式 LSU 协议边界；测试桩由外部 harness 接入。 */
class AnsBackendIO(val params: BundleParams = BundleParams()) extends Bundle {
  // Frontend -> backend.
  val in = Vec(params.renameWidth, Flipped(Decoupled(new StaticInst(params))))

  // Backend -> frontend.
  val stallReason      = Output(new AnsRenameStallReason)
  val frontendRedirect = Output(Valid(new AnsRobFlushInfo(params)))
  val ftqCommit        = Output(Valid(new FtqCommitInfo(params)))

  val mem   = new AnsBackendMemIO(params)
  val debug = Output(new AnsBackendDebugIO(params))
}

class AnsBackend(val params: BundleParams = BundleParams()) extends Module {
  val io = IO(new AnsBackendIO(params))

  val ctrlBlock = Module(new AnsCtrlBlock(params, integratedRob = true))

  // ---- frontend interface ----
  for (lane <- 0 until params.renameWidth) {
    ctrlBlock.io.in(lane).valid := io.in(lane).valid
    ctrlBlock.io.in(lane).bits  := io.in(lane).bits
    io.in(lane).ready           := ctrlBlock.io.in(lane).ready
  }
  io.stallReason := ctrlBlock.io.stallReason

  // ---- internal backend modules ----
  val csr = Module(new AnsCsrStub(params))
  val rob = Module(new AnsRob(params, writebackPorts = AnsIssueParams.nCompletion))

  // One registered redirect is broadcast to frontend, ROB, Rename and execution.
  rob.io.redirectIn             := ctrlBlock.io.redirectOut
  rob.io.snapshotRestore        := ctrlBlock.io.snapshotRestore
  rob.io.restoreDone            := ctrlBlock.io.restoreDone
  rob.io.walkApplied            := ctrlBlock.io.walkApplied
  ctrlBlock.io.robFlush         := rob.io.flushOut
  ctrlBlock.io.robHead          := rob.io.robDeqPtr
  ctrlBlock.io.robTail          := rob.io.debug.enqPtr
  ctrlBlock.io.robRecovering    := rob.io.recovering
  ctrlBlock.io.robRestore       := rob.io.restore
  ctrlBlock.io.snapshotCapture  := rob.io.snapshotCapture
  io.frontendRedirect           := ctrlBlock.io.frontendRedirect
  io.mem.commit                 <> rob.io.lsq
  rob.io.csr.intrBitSet         := false.B
  rob.io.csr.trapTarget         := 0.U
  rob.io.csr.wfiEvent           := false.B
  rob.io.csr.criticalErrorState := false.B

  ctrlBlock.io.fromCsr       := csr.io.decodeState
  ctrlBlock.io.disableFusion := csr.io.disableFusion
  ctrlBlock.io.singleStep    := csr.io.singleStep
  csr.io.trapInstInfo        := ctrlBlock.io.trapInstInfo
  csr.io.robException        := rob.io.exception
  csr.io.retiredInstr        := rob.io.csr.retiredInstr
  csr.io.fflags              := rob.io.csr.fflags
  csr.io.dirtyFs             := rob.io.csr.dirtyFs

  ctrlBlock.io.redirect     := 0.U.asTypeOf(ctrlBlock.io.redirect)
  ctrlBlock.io.rabCommits   := rob.io.rabCommits
  ctrlBlock.io.snpt         := 0.U.asTypeOf(ctrlBlock.io.snpt)
  ctrlBlock.io.lastSnapshot := 0.U.asTypeOf(ctrlBlock.io.lastSnapshot)
  ctrlBlock.io.snptIsFull   := false.B

  rob.io.enq.needAlloc                     := ctrlBlock.io.enqRob.needAlloc
  rob.io.enq.req                           := ctrlBlock.io.enqRob.req
  ctrlBlock.io.enqRob.canAccept            := rob.io.enq.canAccept
  ctrlBlock.io.enqRob.canAcceptForDispatch := rob.io.enq.canAcceptForDispatch
  ctrlBlock.io.enqRob.isEmpty              := rob.io.enq.isEmpty
  ctrlBlock.io.enqRob.resp                 := rob.io.enq.resp

  // ---- Issue / DataPath ----
  val intSchd  = Module(new AnsSchedulerArith(params, AnsIssueParams.intScheduler))
  val fpSchd   = Module(new AnsSchedulerArith(params, AnsIssueParams.fpScheduler))
  val memSchd  = Module(new AnsSchedulerMem(params, AnsIssueParams.memScheduler))
  val dataPath = Module(new AnsDataPath(params))
  val bypass   = Module(new AnsBypassNetwork(params))
  val exuBlock = Module(new AnsExuBlockStub(params))
  val wbDp     = Module(new AnsWbDataPath(params))

  rob.io.writeback             := wbDp.io.toRob
  ctrlBlock.io.branchRedirects := wbDp.io.redirects
  wbDp.io.fromLsuCompletion    := io.mem.storeCompletion

  require(params.loadPipelineWidth == AnsIssueParams.loadExus.size)
  wbDp.io.fromLsu        := io.mem.loadResult
  memSchd.io.memFeedback := io.mem.feedback
  memSchd.io.loadWakeup  := io.mem.loadWakeup

  val schedulerPorts: Seq[(AnsSchedulerIO, AnsSchedulerParams)] = Seq(
    intSchd.io -> AnsIssueParams.intScheduler,
    fpSchd.io  -> AnsIssueParams.fpScheduler,
    memSchd.io -> AnsIssueParams.memScheduler,
  )

  val issueFlush = ctrlBlock.io.redirectOut
  // first/second 是依赖年龄位置；当前契约在 second 撤销预测供数。
  val loadCancel = io.mem.loadCancel
  io.mem.flush := issueFlush
  val loadResults = Module(new AnsLoadResultBridge(params))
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
  require(dpPort == AnsDispatchParams.IQEnqSum, "dispatch port accounting mismatch")

  // ---- 各出队口有效条目数（按全局 exuIdx） ----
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
  require(iqExuPort == AnsIssueParams.nExu, "IQ valid-count exu accounting mismatch")

  // ---- IQ 唤醒总线 ----
  // WakeupQueue 已完成唯一的广播寄存；此处按 EXU owner 组合分发。
  val wakeupOwner = schedulerPorts.flatMap { case (schedulerIO, sp) =>
    sp.exus.map(_.exuIdx -> schedulerIO)
  }.toMap
  require(wakeupOwner.size == AnsIssueParams.nExu, "each EXU must belong to exactly one scheduler")
  val wakeupRaw   = Wire(Vec(AnsIssueParams.nExu, Valid(new AnsIqWakeUp(params))))
  for (e <- 0 until AnsIssueParams.nExu) {
    val w = wakeupOwner(e).wakeupOut(e)
    wakeupRaw(e).valid := w.valid
    wakeupRaw(e).bits  := w.bits
  }
  val wakeupGated = Wire(Vec(AnsIssueParams.nExu, Valid(new AnsIqWakeUp(params))))
  for (e <- 0 until AnsIssueParams.nExu) {
    wakeupGated(e).valid := wakeupRaw(e).valid && !AnsIssueUtils.needFlush(wakeupRaw(e).bits.robIdx, issueFlush)
    wakeupGated(e).bits  := wakeupRaw(e).bits
  }
  val wakeupBus   = wakeupGated
  for ((schedulerIO, _) <- schedulerPorts) {
    schedulerIO.wakeupIn := wakeupBus
  }

  // ---- 唤醒 / 写回 -> Dispatch ----
  val dispatchWakeup = Wire(new AnsIQWakeUpVec(params))
  dispatchWakeup         := 0.U.asTypeOf(dispatchWakeup)
  for ((exuIdx, k) <- AnsIssueParams.intWakeUpExuIdx.zipWithIndex) {
    val w = wakeupBus(exuIdx)
    dispatchWakeup.wakeUpInt(k).valid               := w.valid
    dispatchWakeup.wakeUpInt(k).bits.rfWen          := w.bits.intWen
    dispatchWakeup.wakeUpInt(k).bits.fpWen          := w.bits.fpWen
    dispatchWakeup.wakeUpInt(k).bits.pdest          := w.bits.pdest
    dispatchWakeup.wakeUpInt(k).bits.rcDest         := w.bits.rcDest
    dispatchWakeup.wakeUpInt(k).bits.is0Lat         := w.bits.is0Lat
    dispatchWakeup.wakeUpInt(k).bits.loadDependency := w.bits.loadDependency
  }
  for ((exuIdx, k) <- AnsIssueParams.fpWakeUpExuIdx.zipWithIndex) {
    val w = wakeupBus(exuIdx)
    dispatchWakeup.wakeUpFp(k).valid               := w.valid
    dispatchWakeup.wakeUpFp(k).bits.rfWen          := w.bits.intWen
    dispatchWakeup.wakeUpFp(k).bits.fpWen          := w.bits.fpWen
    dispatchWakeup.wakeUpFp(k).bits.pdest          := w.bits.pdest
    dispatchWakeup.wakeUpFp(k).bits.rcDest         := w.bits.rcDest
    dispatchWakeup.wakeUpFp(k).bits.is0Lat         := w.bits.is0Lat
    dispatchWakeup.wakeUpFp(k).bits.loadDependency := w.bits.loadDependency
  }
  for ((exuIdx, lane) <- AnsIssueParams.memWakeUpExuIdx.zipWithIndex) {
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
    schedulerIO.intWriteBack := wbDp.io.toIntRf
    schedulerIO.fpWriteBack  := wbDp.io.toFpRf
  }

  for (k <- 0 until AnsDispatchParams.nIntWb) {
    ctrlBlock.io.wbPregsInt(k).valid := wbDp.io.toIntRf(k).wen
    ctrlBlock.io.wbPregsInt(k).bits  := wbDp.io.toIntRf(k).addr
  }
  for (k <- 0 until AnsDispatchParams.nFpWb) {
    ctrlBlock.io.wbPregsFp(k).valid := wbDp.io.toFpRf(k).wen
    ctrlBlock.io.wbPregsFp(k).bits  := wbDp.io.toFpRf(k).addr
  }

  ctrlBlock.io.data0CancelToDispatch := dataPath.io.data0CancelToDispatch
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
    Seq.tabulate(AnsIssueParams.nExu)(e => Module(new AnsExuInputPipe(params, AnsIssueParams.exuByIndex(e))))
  for (e <- 0 until AnsIssueParams.nExu) {
    bypass.io.fromDataPath(e).valid      := dataPath.io.toBypassNetwork(e).valid
    bypass.io.fromDataPath(e).bits       := dataPath.io.toBypassNetwork(e).bits
    dataPath.io.toBypassNetwork(e).ready := bypass.io.fromDataPath(e).ready

    exuPipe(e).io.flush      := issueFlush
    exuPipe(e).io.in.valid   := bypass.io.toExu(e).valid
    exuPipe(e).io.in.bits    := bypass.io.toExu(e).bits
    bypass.io.toExu(e).ready := exuPipe(e).io.in.ready

    val memPort = AnsIssueParams.memExus.indexWhere(_.exuIdx == e)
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
      (0 until AnsIssueParams.nExu).map(e => exuBlock.io.uncertainBusy(e) | exuPipe(e).io.uncertainBusy)
    )
  }
  exuBlock.io.uncertainIn <> exuPipe(AnsIssueParams.uncertainOwner.exuIdx).io.uncertainOut
  wbDp.io.fromUncertain <> exuBlock.io.uncertainOut
  bypass.io.rcData      := dataPath.io.rcData
  bypass.io.fromExu     := exuBlock.io.out
  for ((exu, lane) <- AnsIssueParams.loadExus.zipWithIndex) {
    bypass.io.fromExu(exu.exuIdx) := loadResults.io.forward(lane)
  }

  // ---- EXU -> WbDataPath ----
  wbDp.io.fromExu          := exuBlock.io.out
  dataPath.io.intWriteBack := wbDp.io.toIntRf
  dataPath.io.fpWriteBack  := wbDp.io.toFpRf

  // PC 镜像：前端进入 Decode 的第一个槽位按 ftqPtr 更新（RVC 下需改为按实际槽位）。
  val pcWrite = Wire(new AnsPcMemWrite(params))
  pcWrite.wen            := io.in(0).valid && ctrlBlock.io.in(0).ready
  pcWrite.ftqPtr         := io.in(0).bits.ftqPtr
  pcWrite.pc             := io.in(0).bits.pc
  pcWrite.target         := io.in(0).bits.pc + 4.U
  dataPath.io.pcMemWrite := pcWrite

  // Dispatch 的 shadow LSQ 分配器拥有索引；这两个旧返回字段不参与分配。
  ctrlBlock.io.lsqEnq.canAccept := true.B
  ctrlBlock.io.lsqEnq.resp      := 0.U.asTypeOf(ctrlBlock.io.lsqEnq.resp)
  ctrlBlock.io.fromMem          := io.mem.release
  io.mem.lsqEnq.needAlloc       := ctrlBlock.io.lsqEnq.needAlloc
  io.mem.lsqEnq.req             := ctrlBlock.io.lsqEnq.req
  io.mem.lsqEnq.iqAccept        := ctrlBlock.io.lsqEnq.iqAccept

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
  io.debug.rob           := rob.io.debug
  io.debug.robCommits    := rob.io.commits
  io.ftqCommit.valid     := rob.io.commits.commitValid.asUInt.orR
  val lastCommit = PriorityMux(rob.io.commits.commitValid.zip(rob.io.commits.info).reverse)
  io.ftqCommit.bits.ftqPtr    := lastCommit.ftqPtr
  io.ftqCommit.bits.ftqOffset := lastCommit.ftqOffset

  for (port <- 0 until AnsDispatchParams.IQEnqSum) {
    io.debug.iqEnq(port).valid := ctrlBlock.io.toIssueQueues(port).valid
    io.debug.iqEnq(port).bits  := ctrlBlock.io.toIssueQueues(port).bits
  }
}
