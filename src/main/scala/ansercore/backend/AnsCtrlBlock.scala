/* 雁栖湖 CtrlBlock，对应设计文档 §4.1 的 CtrlBlock 子块。
 *
 * 负责 Decode 到 Dispatch 的边界：组合译码 -> T1 保持寄存器（含融合补丁）-> Rename
 * -> renamePipeDispatch -> Dispatch。Dispatch 之后连接 IQ / ROB / LSQ。
 * integratedRob 模式内置重定向仲裁和快照目录，由 AnsBackend 接通 ROB 提交及恢复握手。
 * 独立测试模式仍可从外部驱动 redirect 和快照端口。
 */
package ansercore.backend

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.decode.{AnsDecodeGroup, AnsFusionDecodeInfo, AnsFusionDecoder}
import ansercore.backend.dispatch._
import ansercore.backend.exu.csr.AnsCsrDecodeState
import ansercore.backend.issue.AnsIssueParams
import ansercore.backend.rename._
import ansercore.backend.rob._

/** CtrlBlock 的调试镜像，覆盖 decode-to-rename 边界。 */
class AnsCtrlBlockDebugIO(val params: BundleParams = BundleParams()) extends Bundle {
  val t1Valid       = Output(Vec(params.renameWidth, Bool()))
  val renameInValid = Output(Vec(params.renameWidth, Bool()))
  val renameInReady = Output(Vec(params.renameWidth, Bool()))
  val renameIn      = Output(Vec(params.renameWidth, new DecodedInst(params)))

  val intRat = Output(
    Vec(
      params.renameWidth,
      Vec(2, new AnsRatReadRequest(params.logicalRegWidth)),
    )
  )
  val fpRat  = Output(
    Vec(
      params.renameWidth,
      Vec(3, new AnsRatReadRequest(params.logicalRegWidth)),
    )
  )

  val fusionInfo = Output(Vec(params.renameWidth - 1, new AnsFusionDecodeInfo))
  val dispatch   = Output(new AnsDispatchDebugIO(params))
}

/** CtrlBlock 顶层端口。 */
class AnsCtrlBlockIO(val params: BundleParams = BundleParams()) extends Bundle {
  private val robConfig = AnsRobParams.from(params)
  val robPrecisePending = Input(Bool())
  val robFlushAccepted  = Output(Bool())
  val robFlush          = Input(Valid(new AnsRobFlushInfo(params)))
  val branchRedirects   = Input(Vec(1, Valid(new AnsBranchRedirect(params))))
  val robHead           = Input(new AnsRobPtr(robConfig))
  val robTail           = Input(new AnsRobPtr(robConfig))
  val robRecovering     = Input(Bool())
  val robRestore        = Input(Bool())
  val snapshotCapture   = Input(Valid(new AnsSnapshotPoint(params, robConfig)))
  val snapshotRestore   = Output(Valid(new AnsSnapshotPoint(params, robConfig)))
  val restoreDone       = Output(Bool())
  val walkApplied       = Output(Bool())
  val redirectOut       = Output(Valid(new AnsRenameRedirect(params)))
  val frontendRedirect  = Output(Valid(new AnsRobFlushInfo(params)))

  // Frontend -> CtrlBlock.
  val in            = Vec(params.renameWidth, Flipped(Decoupled(new StaticInst(params))))
  val redirect      = Input(Valid(new AnsRenameRedirect(params)))
  val disableFusion = Input(Bool())

  // CtrlBlock -> frontend .
  val trapInstInfo = Output(Valid(new TrapInstInfo(params)))
  val stallReason  = Output(new AnsRenameStallReason)

  // RAB commit is always external; snapshot inputs are used by standalone mode.
  val rabCommits   = Input(new AnsRabCommitIO(params))
  val snpt         = Input(new AnsSnapshotPort(params))
  val lastSnapshot = Input(Valid(new AnsSnapshotCreate(params, robConfig)))
  val snptIsFull   = Input(Bool())

  // Dispatch -> IQ / ROB / LSQ 边界。
  val toIssueQueues = Vec(AnsDispatchParams.IQEnqSum, Decoupled(new ansercore.backend.issue.AnsScheduleRequest(params)))
  val enqRob        = Flipped(new AnsRobEnqIO(params))
  val lsqEnq        = Output(new AnsLsqEnqOut(params))

  // Scheduler / MemBlock 回送的状态。
  val IQValidNumVec         = Input(Vec(AnsIssueParams.nExu, UInt(AnsDispatchParams.iqValidNumWidth.W)))
  val wbPregsInt            = Input(Vec(AnsDispatchParams.nIntWb, Valid(UInt(params.physicalRegWidth.W))))
  val wbPregsFp             = Input(Vec(AnsDispatchParams.nFpWb, Valid(UInt(params.physicalRegWidth.W))))
  val wakeUpAll             = Input(new AnsIQWakeUpVec(params))
  val data0CancelToDispatch = Input(Vec(AnsDispatchParams.nExu, new CancelSignal(params)))
  val ldCancel              = Input(Vec(params.loadPipelineWidth, new LoadCancel))
  val fromMem               = Input(new AnsMemToDispatchBundle(params))
  val singleStep            = Input(Bool())
  val fromCsr               = Input(new AnsCsrDecodeState)

  val debug = Output(new AnsCtrlBlockDebugIO(params))
}

class AnsCtrlBlock(val params: BundleParams = BundleParams(), val integratedRob: Boolean = false) extends Module {
  val width = params.renameWidth
  require(width >= 2, "fusion needs at least two rename lanes")
  require(params.numSrc >= 3, "RVB23 FMA needs three source slots")

  val io = IO(new AnsCtrlBlockIO(params))

  val controlRedirect = Wire(Valid(new AnsRenameRedirect(params)))
  val snapshotControl = Wire(new AnsSnapshotPort(params))
  val snapshotFull    = Wire(Bool())
  val snapshotLast    = Wire(Valid(new AnsSnapshotCreate(params, AnsRobParams.from(params))))
  val snapshotCreate  = Wire(Valid(new AnsSnapshotCreate(params, AnsRobParams.from(params))))
  io.snapshotRestore  := 0.U.asTypeOf(io.snapshotRestore)
  io.frontendRedirect := 0.U.asTypeOf(io.frontendRedirect)
  io.robFlushAccepted := false.B
  if (integratedRob) {
    val config    = AnsRobParams.from(params)
    val redirects = Module(new AnsRobRedirect(params, config, 1))
    redirects.io.rob            := io.robFlush
    redirects.io.precisePending := io.robPrecisePending
    io.robFlushAccepted         := redirects.io.robAccepted
    redirects.io.branches       := io.branchRedirects
    redirects.io.head           := io.robHead
    redirects.io.tail           := io.robTail
    controlRedirect             := redirects.io.control
    io.frontendRedirect         := redirects.io.out
    val snapshots = Module(new AnsRobSnapshot(params, config))
    snapshots.io.create     := snapshotCreate
    snapshots.io.capture    := io.snapshotCapture
    snapshots.io.redirect   := controlRedirect
    snapshots.io.deqPtr     := io.robHead
    snapshots.io.recovering := io.robRecovering
    snapshotControl         := snapshots.io.control
    snapshotFull            := snapshots.io.full
    snapshotLast            := snapshots.io.lastSnapshot
    io.snapshotRestore      := snapshots.io.selection
  } else {
    controlRedirect := io.redirect
    snapshotControl := io.snpt
    snapshotFull    := io.snptIsFull
    snapshotLast    := io.lastSnapshot
  }
  io.redirectOut      := controlRedirect

  val decode = Module(new AnsDecodeGroup(params))
  val fusion = Module(new AnsFusionDecoder(params))
  val rename = Module(new AnsRename(params, phasedRecovery = integratedRob))
  rename.io.recovering := io.robRecovering
  rename.io.restore    := io.robRestore
  snapshotCreate       := rename.io.snapshotCreated
  io.restoreDone       := rename.io.restoreDone
  io.walkApplied       := rename.io.walkApplied

  val renamePipe = Module(new AnsRenamePipeDispatch(params))
  val dispatch   = Module(new AnsDispatch(params))

  // ---- combinational decode ----
  decode.io.fromCsr := io.fromCsr
  for (lane <- 0 until width) {
    decode.io.in(lane).valid := io.in(lane).valid
    decode.io.in(lane).bits  := io.in(lane).bits
    io.in(lane).ready        := decode.io.in(lane).ready
  }

  // ---- T1 holding register at the decode/rename boundary ----
  val t1Valid   = RegInit(VecInit(Seq.fill(width)(false.B)))
  val decodedT1 = Reg(Vec(width, new DecodedInst(params)))

  val visibleValid = VecInit(t1Valid.zip(fusion.io.clear).map { case (valid, clear) => valid && !clear })
  val fired        = visibleValid
    .zip(rename.io.in.map(_.ready))
    .map { case (valid, ready) => !valid || ready } // only when no fuse should be valid
    .reduce(_ && _)
  val accept       = fired && !controlRedirect.valid
  decode.io.accept := accept

  // Fusion samples the same accepted transaction as decodedT1.
  fusion.io.disableFusion := io.disableFusion || io.singleStep
  fusion.io.accept        := accept
  for (lane <- 0 until width) {
    fusion.io.in(lane).valid := io.in(lane).valid
    fusion.io.in(lane).bits  := decode.io.out(lane)
  }

  when(controlRedirect.valid) {
    t1Valid := VecInit(Seq.fill(width)(false.B))
  }.elsewhen(fired) {
    decodedT1 := decode.io.out
    t1Valid   := VecInit(io.in.map(_.valid))
  }.otherwise {
    for (lane <- 0 until width) {
      when(rename.io.in(lane).fire) {
        t1Valid(lane) := false.B
      }
    }
  }

  // Fusion patches the held instruction before it enters rename.
  val renameBits = Wire(Vec(width, new DecodedInst(params)))
  renameBits := decodedT1
  when(io.singleStep)(renameBits.foreach(_.canRobCompress := false.B))
  for (lane <- 0 until width - 1) {
    fusion.io.out(lane).bits.update(renameBits(lane))
    when(fusion.io.clear(lane + 1)) {
      renameBits(lane).retireCount     := 2.U
      renameBits(lane).nextPc          := decodedT1(lane + 1).nextPc
      renameBits(lane).commitFtqOffset := decodedT1(lane + 1).ftqOffset
    }
    rename.io.fusionInfo(lane).rs2FromRs1  := fusion.io.info(lane).rs2FromRs1
    rename.io.fusionInfo(lane).rs2FromRs2  := fusion.io.info(lane).rs2FromRs2
    rename.io.fusionInfo(lane).rs2FromZero := fusion.io.info(lane).rs2FromZero
  }

  for (lane <- 0 until width) {
    rename.io.in(lane).valid := visibleValid(lane) && !controlRedirect.valid
    rename.io.in(lane).bits  := renameBits(lane)
  }

  // RAT early read: addresses come from the pre-fusion decode result; hold comes
  // from the T1 state so a stalled group keeps reading the same mapping.
  val holdRatRequest = t1Valid.asUInt.orR && !fired
  for (lane <- 0 until width) {
    for (port <- 0 until 2) {
      rename.io.intReadPorts(lane)(port).addr := decode.io.out(lane).logicalSrc(port)
      rename.io.intReadPorts(lane)(port).hold := t1Valid(lane) && holdRatRequest
    }
    for (port <- 0 until 3) {
      rename.io.fpReadPorts(lane)(port).addr := decode.io.out(lane).logicalSrc(port)
      rename.io.fpReadPorts(lane)(port).hold := t1Valid(lane) && holdRatRequest
    }
  }

  // ---- rename external ports ----
  rename.io.redirect     := controlRedirect
  rename.io.rabCommits   := io.rabCommits
  rename.io.snpt         := snapshotControl
  rename.io.lastSnapshot := snapshotLast
  rename.io.snptIsFull   := snapshotFull

  // ---- Rename -> renamePipeDispatch -> Dispatch ----
  for (lane <- 0 until width) {
    renamePipe.io.in(lane).valid := rename.io.out(lane).valid
    renamePipe.io.in(lane).bits  := rename.io.out(lane).bits
    rename.io.out(lane).ready    := renamePipe.io.in(lane).ready

    dispatch.io.fromRename(lane).valid := renamePipe.io.out(lane).valid
    dispatch.io.fromRename(lane).bits  := renamePipe.io.out(lane).bits
    renamePipe.io.out(lane).ready      := dispatch.io.fromRename(lane).ready
  }
  renamePipe.io.flush      := controlRedirect.valid
  renamePipe.io.outAllFire := dispatch.io.toRenameAllFire

  // IQ 预选使用同拍的 T1 组（融合补丁后），比 fromRename 早一拍。
  for (lane <- 0 until width) {
    dispatch.io.renameIn(lane).valid := visibleValid(lane) && !controlRedirect.valid
    dispatch.io.renameIn(lane).bits  := renameBits(lane)
  }

  dispatch.io.redirect              := controlRedirect
  dispatch.io.IQValidNumVec         := io.IQValidNumVec
  dispatch.io.wbPregsInt            := io.wbPregsInt
  dispatch.io.wbPregsFp             := io.wbPregsFp
  dispatch.io.wakeUpAll             := io.wakeUpAll
  dispatch.io.data0CancelToDispatch := io.data0CancelToDispatch
  dispatch.io.ldCancel              := io.ldCancel
  dispatch.io.fromMem               := io.fromMem
  dispatch.io.singleStep            := io.singleStep

  for (port <- 0 until AnsDispatchParams.IQEnqSum) {
    io.toIssueQueues(port).valid          := dispatch.io.toIssueQueues(port).valid
    io.toIssueQueues(port).bits           := dispatch.io.toIssueQueues(port).bits
    dispatch.io.toIssueQueues(port).ready := io.toIssueQueues(port).ready
  }

  io.enqRob.probe                         := dispatch.io.enqRob.probe
  io.enqRob.needAlloc                     := dispatch.io.enqRob.needAlloc
  io.enqRob.req                           := dispatch.io.enqRob.req
  dispatch.io.enqRob.canAcceptForDispatch := io.enqRob.canAcceptForDispatch
  dispatch.io.enqRob.isEmpty              := io.enqRob.isEmpty

  io.lsqEnq.req := dispatch.io.lsqEnq.req

  io.stallReason := rename.io.stallReason

  // Report the oldest exceptional instruction when it actually leaves decode.
  val exceptionFire   = VecInit((0 until width).map { lane =>
    rename.io.in(lane).fire && renameBits(lane).hasException
  })
  val oldestException = PriorityEncoder(exceptionFire)
  io.trapInstInfo.valid := exceptionFire.asUInt.orR
  io.trapInstInfo.bits  := 0.U.asTypeOf(new TrapInstInfo(params))
  when(io.trapInstInfo.valid) {
    io.trapInstInfo.bits.fromDecodedInst(renameBits(oldestException))
  }

  io.debug.t1Valid       := t1Valid
  io.debug.renameInValid := VecInit(rename.io.in.map(_.valid))
  io.debug.renameInReady := VecInit(rename.io.in.map(_.ready))
  io.debug.renameIn      := renameBits
  io.debug.intRat        := rename.io.intReadPorts
  io.debug.fpRat         := rename.io.fpReadPorts
  io.debug.fusionInfo    := fusion.io.info
  io.debug.dispatch      := dispatch.io.debug
}
