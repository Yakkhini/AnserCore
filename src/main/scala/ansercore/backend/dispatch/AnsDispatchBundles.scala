/* Dispatch interfaces to ROB, LSQ and Scheduler. Enqueue directions use the receiving block's viewpoint, matching
 * XiangShan RobEnqIO/LsqEnqIO; Dispatch/CtrlBlock uses Flipped. Other bundles carry directionless data.
 */
package ansercore.backend.dispatch

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._

/** LQ/SQ indices returned by LsqEnqCtrl in the current cycle. */
class AnsLSIdx(val params: BundleParams = BundleParams()) extends Bundle {
  val lqIdx = UInt(params.queueIndexWidth.W)
  val sqIdx = UInt(params.queueIndexWidth.W)
}

/** ROB sees retirement metadata and one normalized exception payload, never DynInst. */
class AnsRobAdmission(val params: BundleParams) extends Bundle {
  val robIdx                     = UInt(params.robIndexWidth.W)
  val robUopIdx                  = UInt(params.uop.uopIndexWidth.W)
  val group                      = new ansercore.backend.AnsRobGroupInfo(params.uop)
  val ftqPtr                     = new FtqPtr(params)
  val lastOffset                 = UInt(params.ftqOffsetWidth.W)
  val lastIsRvc                  = Bool()
  val isControlFlow              = Bool()
  val commitType                 = CommitType()
  val exceptionBits              = UInt(params.exceptionBits.W)
  val trapPayload                = UInt(params.instructionWidth.W)
  val replayInst                 = Bool()
  val commitSelfFlush            = Bool()
  val blockBackward              = Bool()
  val isWfi                      = Bool()
  val intWen                     = Bool()
  val fpWen                      = Bool()
  val logicalDest                = UInt(params.logicalRegWidth.W)
  val pdest                      = UInt(params.physicalRegWidth.W)
  val eliminatedMove             = Bool()
  val snapshotFirst              = Bool()
  val snapshotSlot               = UInt(2.W)
  def hasException: Bool         = exceptionBits.orR
  def needWriteRf: Bool          = intWen || fpWen
  def fromDyn(in: DynInst): Unit = {
    val derived = Set("lastOffset", "isControlFlow", "trapPayload", "isWfi", "replayInst")
    elements.foreach { case (name, data) => if (!derived(name)) data := in.elements(name) }
    lastOffset := in.commitFtqOffset
    replayInst    := false.B
    isControlFlow := FuType.isControlFlow(in.fuType) || (in.fuType === FuType.csr.U &&
      (in.fuOpType === CSROpType.mret || in.fuOpType === CSROpType.sret))
    isWfi         := in.fuType === FuType.csr.U && in.fuOpType === CSROpType.wfi
    val cause = ansercore.backend.exu.csr.AnsExceptionCause.code(in.exceptionBits)
    trapPayload := Mux(
      cause === 2.U,
      Mux(in.instr(1, 0) === 3.U, in.instr, in.instr(15, 0)),
      Mux((cause === 1.U || cause === 12.U) && in.fetchFaultSecondHalf, 2.U, 0.U),
    )
  }
}

/** ROB enqueue interface from ROB's viewpoint. */
class AnsRobEnqIO(val params: BundleParams = BundleParams()) extends Bundle {
  val canAcceptForDispatch = Output(Bool())
  val isEmpty              = Output(Bool())
  val needAlloc            = Input(Vec(params.renameWidth, Bool()))
  val req                  = Input(Vec(params.renameWidth, Valid(new AnsRobAdmission(params))))
}

/** LSQ enqueue interface from LSQ's viewpoint. */
class AnsLsqEnqIO(val params: BundleParams = BundleParams()) extends Bundle {
  val canAccept = Output(Bool())
  val needAlloc = Input(Vec(params.renameWidth, UInt(2.W)))
  val req       = Input(Vec(params.renameWidth, Valid(new AnsLsqAllocRequest(params))))
  val iqAccept  = Input(Vec(params.renameWidth, Bool()))
  val resp      = Output(Vec(params.renameWidth, new AnsLSIdx(params)))
}

/** Registered LsqEnqCtrl-to-LSQ enqueue request, excluding LSQ canAccept/resp return signals. */
class AnsLsqAllocRequest(val params: BundleParams) extends Bundle {
  val robIdx                     = UInt(params.robIndexWidth.W)
  val robUopIdx                  = UInt(params.uop.uopIndexWidth.W)
  val allocate                   = UInt(2.W) // bit 0 LQ, bit 1 SQ
  val fuOpType                   = FuOpType()
  val ftqPtr                     = new FtqPtr(params)
  val ftqOffset                  = UInt(params.ftqOffsetWidth.W)
  val pdest                      = UInt(params.physicalRegWidth.W)
  val intWen                     = Bool()
  val fpWen                      = Bool()
  val aqrl                       = UInt(2.W)
  def fromDyn(in: DynInst): Unit = {
    elements.foreach { case (name, data) =>
      if (name != "allocate" && name != "aqrl") data := in.elements(name)
    }
    allocate := Cat(
      FuType.isStore(in.fuType) || FuType.isAtomic(in.fuType),
      FuType.isLoad(in.fuType) || FuType.isAtomic(in.fuType),
    )
    aqrl     := in.instr(26, 25)
  }
}

/** Allocator adds queue ownership after accepting the narrow request. */
class AnsLsqAllocation(override val params: BundleParams) extends AnsLsqAllocRequest(params) {
  val lqIdx = UInt(params.queueIndexWidth.W)
  val sqIdx = UInt(params.queueIndexWidth.W)
}

/** Early dispatch routing only needs the functional-unit class. */
class AnsDispatchPreselect extends Bundle {
  val fuType = FuType()
}

class AnsLsqEnqOut(val params: BundleParams = BundleParams()) extends Bundle {
  val req = Vec(params.renameWidth, Valid(new AnsLsqAllocation(params)))
}

/** Commit and cancellation release counts from MemBlock to Dispatch. */
class AnsMemToDispatchBundle(val params: BundleParams = BundleParams()) extends Bundle {
  private val countWidth = log2Up(params.commitWidth + 1)
  val lcommit            = UInt(countWidth.W)
  val scommit            = UInt(countWidth.W)
  val lqCancelCnt        = UInt(log2Ceil(AnsDispatchParams.lqEntries + 1).W)
  val sqCancelCnt        = UInt(log2Ceil(AnsDispatchParams.sqEntries + 1).W)
}

/** One event in a Scheduler wakeup vector. */
class AnsIQWakeUpBundle(val params: BundleParams = BundleParams()) extends Bundle {
  val rfWen          = Bool()
  val fpWen          = Bool()
  val pdest          = UInt(params.physicalRegWidth.W)
  val rcDest         = Option.when(params.enableRegCache)(UInt(params.regCacheIndexWidth.W))
  val is0Lat         = Bool()
  val loadDependency = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))
}

/** Wakeup vectors for the three Scheduler classes. */
class AnsIQWakeUpVec(val params: BundleParams = BundleParams()) extends Bundle {
  val wakeUpInt = Vec(AnsDispatchParams.nIntWakeUp, Valid(new AnsIQWakeUpBundle(params)))
  val wakeUpFp  = Vec(AnsDispatchParams.nFpWakeUp, Valid(new AnsIQWakeUpBundle(params)))
  val wakeUpMem = Vec(AnsDispatchParams.nMemWakeUp, Valid(new AnsIQWakeUpBundle(params)))
}

/** Dispatch debug view. */
class AnsDispatchDebugIO(val params: BundleParams = BundleParams()) extends Bundle {
  private val rankWidth = log2Up(params.renameWidth + 1)

  val allowDispatch         = Vec(params.renameWidth, Bool())
  val blockedByWaitForward  = Vec(params.renameWidth, Bool())
  val notBlockedByPrevious  = Vec(params.renameWidth, Bool())
  val uopBlockByIQ          = Vec(params.renameWidth, Bool())
  val lsqCanAccept          = Bool()
  val lqFreeCount           = UInt(log2Up(AnsDispatchParams.lqEntries + 1).W)
  val sqFreeCount           = UInt(log2Up(AnsDispatchParams.sqEntries + 1).W)
  val uopSelIQ              = Vec(params.renameWidth, Vec(AnsDispatchParams.IQNum, Bool()))
  val uopSelIQMatrix        = Vec(params.renameWidth, Vec(AnsDispatchParams.IQNum, UInt(rankWidth.W)))
  val fromRenameUpdateValid = Vec(params.renameWidth, Bool())
  val enqRobReqValid        = Vec(params.renameWidth, Bool())
  val toIssueQueuesValid    = Vec(AnsDispatchParams.IQEnqSum, Bool())
}
