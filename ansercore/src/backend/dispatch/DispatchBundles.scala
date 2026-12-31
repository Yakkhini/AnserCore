// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Dispatch interfaces to ROB, LSQ and Scheduler. Enqueue directions use the receiving block's viewpoint, matching
 * XiangShan ROBEnqIO/LSQEnqIO; Dispatch/CtrlBlock uses Flipped. Other bundles carry directionless data.
 */
package ansercore.backend.dispatch

import ansercore.backend.BackendParameters.ftqParameters

import ansercore.frontend.ftq.FTQPtr

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._

/** LQ/SQ indices returned by LSQEnqCtrl in the current cycle. */
class LSIdx(val params: BundleParams = BundleParams()) extends Bundle {
  val lqIdx = UInt(params.queueIndexWidth.W)
  val sqIdx = UInt(params.queueIndexWidth.W)
}

/** ROB sees retirement metadata and one normalized exception payload, never DynInst. */
class ROBAdmission(val params: BundleParams) extends Bundle {
  val robIdx                     = UInt(params.robIndexWidth.W)
  val robUopIdx                  = UInt(params.uop.uopIndexWidth.W)
  val group                      = new ansercore.backend.ROBGroupInfo(params.uop)
  val ftqPtr                     = new FTQPtr
  val lastOffset                 = UInt(params.ftqOffsetWidth.W)
  val lastIsRVC                  = Bool()
  val isControlFlow              = Bool()
  val commitType                 = CommitType()
  val exceptionBits              = UInt(params.exceptionBits.W)
  val trapPayload                = UInt(params.instructionWidth.W)
  val replayInst                 = Bool()
  val commitSelfFlush            = Bool()
  val blockBackward              = Bool()
  val isWFI                      = Bool()
  val intWen                     = Bool()
  val fpWen                      = Bool()
  val logicalDest                = UInt(params.logicalRegWidth.W)
  val pdest                      = UInt(params.physicalRegWidth.W)
  val eliminatedMove             = Bool()
  val snapshotFirst              = Bool()
  val snapshotSlot               = UInt(2.W)
  def hasException: Bool         = exceptionBits.orR
  def needWriteRF: Bool          = intWen || fpWen
  def fromDyn(in: DynInst): Unit = {
    val derived = Set("lastOffset", "isControlFlow", "trapPayload", "isWFI", "replayInst")
    elements.foreach { case (name, data) => if (!derived(name)) data := in.elements(name) }
    lastOffset := in.commitFTQOffset
    replayInst    := false.B
    isControlFlow := FUType.isControlFlow(in.fuType) || (in.fuType === FUType.CSR.U &&
      (in.fuOpType === CSROpType.mret || in.fuOpType === CSROpType.sret))
    isWFI         := in.fuType === FUType.CSR.U && in.fuOpType === CSROpType.wfi
    val cause = ansercore.backend.exu.csr.ExceptionCause.code(in.exceptionBits)
    trapPayload := Mux(
      cause === 2.U,
      Mux(in.instr(1, 0) === 3.U, in.instr, in.instr(15, 0)),
      Mux((cause === 1.U || cause === 12.U) && in.fetchFaultSecondHalf, 2.U, 0.U),
    )
  }
}

/** ROB enqueue interface from ROB's viewpoint. */
class ROBEnqIO(val params: BundleParams = BundleParams()) extends Bundle {
  val canAcceptForDispatch = Output(Bool())
  val isEmpty              = Output(Bool())
  val needAlloc            = Input(Vec(params.renameWidth, Bool()))
  // A candidate satisfies all non-ROB conditions. Only valid && canAcceptForDispatch allocates.
  val req                  = Input(Vec(params.renameWidth, Valid(new ROBAdmission(params))))
}

/** LSQ enqueue interface from LSQ's viewpoint. */
class LSQEnqIO(val params: BundleParams = BundleParams()) extends Bundle {
  val canAccept = Output(Bool())
  val req       = Input(Vec(params.renameWidth, Valid(new LSQAllocRequest(params))))
  val iqAccept  = Input(Vec(params.renameWidth, Bool()))
  val resp      = Output(Vec(params.renameWidth, new LSIdx(params)))
}

/** Registered LSQEnqCtrl-to-LSQ enqueue request, excluding LSQ canAccept/resp return signals. */
class LSQAllocRequest(val params: BundleParams) extends Bundle {
  val robIdx                     = UInt(params.robIndexWidth.W)
  val robUopIdx                  = UInt(params.uop.uopIndexWidth.W)
  val allocate                   = UInt(2.W) // bit 0 LQ, bit 1 SQ
  val fuOpType                   = FUOpType()
  val ftqPtr                     = new FTQPtr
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
      FUType.isStore(in.fuType) || FUType.isAtomic(in.fuType),
      FUType.isLoad(in.fuType) || FUType.isAtomic(in.fuType),
    )
    aqrl     := in.instr(26, 25)
  }
}

/** Allocator adds queue ownership after accepting the narrow request. */
class LSQAllocation(override val params: BundleParams) extends LSQAllocRequest(params) {
  val lqIdx = UInt(params.queueIndexWidth.W)
  val sqIdx = UInt(params.queueIndexWidth.W)
}

/** Early dispatch routing only needs the functional-unit class. */
class DispatchPreselect extends Bundle {
  val fuType = FUType()
}

class LSQEnqOut(val params: BundleParams = BundleParams()) extends Bundle {
  val req = Vec(params.renameWidth, Valid(new LSQAllocation(params)))
}

/** Commit and cancellation release counts from MemBlock to Dispatch. */
class MemToDispatchBundle(val params: BundleParams = BundleParams()) extends Bundle {
  private val countWidth = log2Up(params.commitWidth + 1)
  val lcommit            = UInt(countWidth.W)
  val scommit            = UInt(countWidth.W)
  val lqCancelCnt        = UInt(log2Ceil(DispatchParams.LQEntries + 1).W)
  val sqCancelCnt        = UInt(log2Ceil(DispatchParams.SQEntries + 1).W)
}

/** One event in a Scheduler wakeup vector. */
class IQWakeUpBundle(val params: BundleParams = BundleParams()) extends Bundle {
  val rfWen          = Bool()
  val fpWen          = Bool()
  val pdest          = UInt(params.physicalRegWidth.W)
  val is0Lat         = Bool()
  val loadDependency = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))
}

/** Wakeup vectors for the three Scheduler classes. */
class IQWakeUpVec(val params: BundleParams = BundleParams()) extends Bundle {
  val wakeUpInt = Vec(DispatchParams.nIntWakeUp, Valid(new IQWakeUpBundle(params)))
  val wakeUpFP  = Vec(DispatchParams.nFPWakeUp, Valid(new IQWakeUpBundle(params)))
  val wakeUpMem = Vec(DispatchParams.nMemWakeUp, Valid(new IQWakeUpBundle(params)))
}

/** Dispatch debug view. */
class DispatchDebugIO(val params: BundleParams = BundleParams()) extends Bundle {
  private val rankWidth = log2Up(params.renameWidth + 1)

  val allowDispatch         = Vec(params.renameWidth, Bool())
  val blockedByWaitForward  = Vec(params.renameWidth, Bool())
  val notBlockedByPrevious  = Vec(params.renameWidth, Bool())
  val uopBlockByIQ          = Vec(params.renameWidth, Bool())
  val lsqCanAccept          = Bool()
  val lqFreeCount           = UInt(log2Up(DispatchParams.LQEntries + 1).W)
  val sqFreeCount           = UInt(log2Up(DispatchParams.SQEntries + 1).W)
  val uopSelIQ              = Vec(params.renameWidth, Vec(DispatchParams.iqNum, Bool()))
  val uopSelIQMatrix        = Vec(params.renameWidth, Vec(DispatchParams.iqNum, UInt(rankWidth.W)))
  val fromRenameUpdateValid = Vec(params.renameWidth, Bool())
  val enqROBReqValid        = Vec(params.renameWidth, Bool())
  val toIssueQueuesValid    = Vec(DispatchParams.iqEnqSum, Bool())
}
