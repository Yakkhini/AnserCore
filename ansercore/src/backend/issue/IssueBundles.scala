// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Issue-domain interface bundles depend on Chisel and backend/Bundles.scala. IssueParams determines
 * Scheduler/DataPath dimensions at elaboration.
 */
package ansercore.backend.issue

import ansercore.backend.BackendParameters.ftqParameters

import ansercore.frontend.ftq.FTQPtr

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles
import ansercore.backend.Bundles.{IssueQueueParams => _, _}
import ansercore.mem._
import ansercore.backend.datapath.DataPathToIQIO
import ansercore.backend.rename.RenameRedirect

/** Writeback wakeup from a PRF write port. */
class WBWakeUp(val params: BundleParams = BundleParams()) extends Bundle {
  val intWen = Bool()
  val fpWen  = Bool()
  val pdest  = UInt(params.physicalRegWidth.W)
}

/** Speculative IQ wakeup, including wakeup across IQs. */
class IQWakeUp(val params: BundleParams = BundleParams()) extends Bundle {
  val robIdx         = UInt(params.robIndexWidth.W)
  val intWen         = Bool()
  val fpWen          = Bool()
  val pdest          = UInt(params.physicalRegWidth.W)
  val loadDependency = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))
  val is0Lat         = Bool()
}

/** Tracking state for one source. */
class SrcStatus(val params: BundleParams = BundleParams()) extends Bundle {
  val psrc              = UInt(params.physicalRegWidth.W)
  val srcType           = SrcType()
  val srcState          = SourceState()
  val dataSources       = DataSource()
  val srcLoadDependency = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))

  /** Producer ExeUnit index plus one; zero means ready without an IQ wakeup source. */
  val exuSources  = UInt(log2Ceil(params.maxEXUCount + 1).W)
  val regCacheIdx = Option.when(params.enableRegCache)(UInt(params.regCacheIndexWidth.W))
}

/** Two-bit saturating post-issue counter. data0/data1 select responses by dequeue port; afterward Mem-IQ matches
  * feedback by request identity. The count passes afterDataPath while awaiting terminal LSU feedback and stops at
  * saturated, also used when not issued.
  */
object IssueTimer {
  final val Width         = 2
  final val Data0         = 0
  final val Data1         = 1
  final val AfterDataPath = 2
  final val Saturated     = 3
}

/** Entry state. */
class EntryStatus(
  val params: BundleParams = BundleParams(),
  val iq:     IssueQueueParams,
) extends Bundle {
  val robIdx    = UInt(params.robIndexWidth.W)
  val fuType    = FUType()
  val srcStatus = Vec(iq.numSrc, new SrcStatus(params))
  val issued    = Bool()

  /** Entry has issued at least once; remains true during retries, unlike current issued state. */
  val hasIssued  = Bool()
  val issueTimer = UInt(IssueTimer.Width.W)
  val deqPortIdx = UInt(math.max(1, log2Ceil(iq.numDeq)).W)

  def srcReady: Bool = VecInit(srcStatus.map { src =>
    !SrcType.isRegister(src.srcType) || SourceState.isReady(src.srcState)
  }).asUInt.andR

  def canIssue: Bool = srcReady && !issued
}

class ScheduleRequest(val params: BundleParams) extends Bundle {
  val instr                      = UInt(params.instructionWidth.W)
  val fuOpType                   = FUOpType()
  val immType                    = ImmType()
  val imm                        = UInt(ImmPacking.Width.W)
  val pdest                      = UInt(params.physicalRegWidth.W)
  val intWen                     = Bool()
  val fpWen                      = Bool()
  val commitSelfFlush            = Bool()
  val ftqPtr                     = new FTQPtr
  val ftqOffset                  = UInt(params.ftqOffsetWidth.W)
  val robUopIdx                  = UInt(params.uop.uopIndexWidth.W)
  val lqIdx                      = UInt(params.queueIndexWidth.W)
  val sqIdx                      = UInt(params.queueIndexWidth.W)
  val robIdx                     = UInt(params.robIndexWidth.W)
  val fuType                     = FUType()
  val psrc                       = Vec(params.numSrc, UInt(params.physicalRegWidth.W))
  val srcType                    = Vec(params.numSrc, SrcType())
  val srcState                   = Vec(params.numSrc, SourceState())
  val srcLoadDependency          = Vec(params.numSrc, Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W)))
  val useRegCache                = Option.when(params.enableRegCache)(Vec(params.numSrc, Bool()))
  val regCacheIdx                = Option.when(params.enableRegCache)(Vec(params.numSrc, UInt(params.regCacheIndexWidth.W)))
  def fromDyn(in: DynInst): Unit = {
    this            := 0.U.asTypeOf(this)
    instr           := in.instr
    fuOpType        := in.fuOpType
    immType         := in.immType
    imm             := in.imm
    pdest           := in.pdest
    intWen          := in.intWen
    fpWen           := in.fpWen
    commitSelfFlush := in.commitSelfFlush
    ftqPtr          := in.ftqPtr
    ftqOffset       := in.ftqOffset
    robUopIdx       := in.robUopIdx
    robIdx          := in.robIdx
    fuType          := in.fuType
    psrc            := in.psrc
    srcType         := in.srcType
  }
}

/** Immutable issue payload. ROB/group, rename and source tracking stay with their owners. */
class IssuePayload(val params: BundleParams, val iq: IssueQueueParams = IssueParams.allIQs.head) extends Bundle {
  private val control = iq.fuTypes.exists(f => f == FUType.CSR || f == FUType.Fence)
  private val alu     = iq.fuTypes.contains(FUType.ALU)
  private val branch  = iq.fuTypes.exists(f => f == FUType.BRH || f == FUType.JMP)
  val raw             = Option.when(control)(UInt(params.instructionWidth.W))
  val usesPCField     = Option.when(alu && !control)(Bool())
  val rm              = Option.when(iq.isFP)(UInt(3.W))
  val aqrl            =
    Option.when(iq.fuTypes.contains(FUType.MOU) && !iq.exus.forall(_.memRole.contains(StoreData)))(UInt(2.W))
  val fuOpType        = FUOpType()
  val immType         = ImmType()
  val pdest           = UInt(params.physicalRegWidth.W)
  val intWen          = Bool()
  val fpWen           = Bool()
  val commitSelfFlush = Bool()
  val anchor          = Option.when(alu || branch)(new ansercore.backend.datapath.PCAnchor(params))
  val isRVCField      = Option.when(branch)(Bool())
  val robUopIdx       = UInt(params.uop.uopIndexWidth.W)
  val lqIndex         = Option.when(iq.isMem)(UInt(params.queueIndexWidth.W))
  val sqIndex         = Option.when(iq.isMem)(UInt(params.queueIndexWidth.W))

  def ftqPtr: FTQPtr                     = anchor.map(_.ftqPtr).getOrElse(0.U.asTypeOf(new FTQPtr))
  def ftqOffset: UInt                    = anchor.map(_.ftqOffset).getOrElse(0.U(params.ftqOffsetWidth.W))
  def instIsRVC: Bool                    = isRVCField.getOrElse(false.B)
  def lqIdx: UInt                        = lqIndex.getOrElse(0.U(params.queueIndexWidth.W))
  def sqIdx: UInt                        = sqIndex.getOrElse(0.U(params.queueIndexWidth.W))
  // Combinational compatibility view; only the named fields above occupy IQ storage.
  def instr: UInt                        = raw.getOrElse(
    Mux(usesPCField.getOrElse(false.B), "h17".U(32.W), 0.U(32.W)) |
      (rm.getOrElse(0.U(3.W)) << 12) | (aqrl.getOrElse(0.U(2.W)) << 25)
  )
  def fromDyn(in: ScheduleRequest): Unit = {
    fuOpType        := in.fuOpType
    immType         := in.immType
    pdest           := in.pdest
    intWen          := in.intWen
    fpWen           := in.fpWen
    commitSelfFlush := in.commitSelfFlush
    robUopIdx       := in.robUopIdx
    raw.foreach(_ := in.instr)
    usesPCField.foreach(_ := in.instr(6, 0) === "h17".U)
    rm.foreach(_ := in.instr(14, 12))
    aqrl.foreach(_ := in.instr(26, 25))
    anchor.foreach { a =>
      a.ftqPtr    := in.ftqPtr
      a.ftqOffset := in.ftqOffset
    }
    isRVCField.foreach(_ := in.instr(1, 0) =/= 3.U)
    lqIndex.foreach(_ := in.lqIdx)
    sqIndex.foreach(_ := in.sqIdx)
  }
}

class EntryBundle(
  val params: BundleParams = BundleParams(),
  val iq:     IssueQueueParams,
) extends Bundle {
  val status  = new EntryStatus(params, iq)
  val imm     = UInt(ImmPacking.Width.W)
  val payload = new IssuePayload(params, iq)
}

/** Complete issue selection result. Entry and operand metadata must use the same selector. Issue metadata includes
  * current IQ hits and dependencies aged once for data0; migration uses a separate next state.
  */
class SelectedEntry(val params: BundleParams, val iq: IssueQueueParams) extends Bundle {
  val robIdx         = UInt(params.robIndexWidth.W)
  val fuType         = FUType()
  val payload        = new IssuePayload(params, iq)
  val imm            = UInt(ImmPacking.Width.W)
  val srcType        = Vec(iq.numSrc, SrcType())
  val psrc           = Vec(iq.numSrc, UInt(params.physicalRegWidth.W))
  val regCacheIdx    = Option.when(params.enableRegCache)(Vec(iq.numSrc, UInt(params.regCacheIndexWidth.W)))
  val dataSources    = Vec(iq.numSrc, DataSource())
  val forwardMask    = UInt(IssueParams.zeroLatencySources.size.W)
  val exuSources     = Vec(iq.numSrc, UInt(log2Ceil(params.maxEXUCount + 1).W))
  val loadDependency = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))
  val isFirstIssue   = Bool()
}

class IssueQueuePerf(val iq: IssueQueueParams) extends Bundle {
  val occupancy  = Vec(iq.numEntries + 1, UInt(32.W))
  val readyCount = UInt(32.W)
  val attempts   = UInt(32.W)
  val retries    = UInt(32.W)
}

class IssueQueueStatus extends Bundle {
  val validCnt = UInt(IssueParams.iqValidNumWidth.W)
}

/** Interface between Entries and IssueQueue control. */
class EntriesIO(
  val params: BundleParams = BundleParams(),
  val iq:     IssueQueueParams,
) extends Bundle {
  val flush = Input(Valid(new RenameRedirect(params)))

  val enq = Vec(iq.numEnq, Flipped(Valid(new EntryBundle(params, iq))))

  val wakeUpFromWB = Vec(iq.wbWakeUpCount, Flipped(Valid(new WBWakeUp(params))))
  val wakeUpFromIQ = Vec(iq.wakeupSourceEXUIdx.size, Flipped(Valid(new IQWakeUp(params))))
  val data0Cancel  = Input(Vec(IssueParams.nEXU, Bool()))
  val ldCancel     = Vec(params.loadPipelineWidth, Flipped(new LoadCancel))

  val history = Input(new EnqWakeupHistory(params, iq))

  val data0Resp   = Vec(iq.numDeq, Flipped(Valid(new IssueEntryResponse(params))))
  val data1Resp   = Vec(iq.numDeq, Flipped(Valid(new IssueEntryResponse(params))))
  val memFeedback = Option.when(iq.needsMemFeedback)(Input(Vec(iq.numDeq, new MemFeedbackPorts(params))))

  val deqSelOH = Vec(iq.numDeq, Flipped(Valid(UInt(iq.numEntries.W))))

  val enqEntryEnqReady = Vec(iq.numEnq, Output(Bool()))

  val valid                = Output(UInt(iq.numEntries.W))
  val issued               = Output(UInt(iq.numEntries.W))
  val canIssue             = Output(UInt(iq.numEntries.W))
  val intWrites            = Output(UInt(iq.numEntries.W))
  val fpWrites             = Output(UInt(iq.numEntries.W))
  val cancelled            = Output(UInt(iq.numEntries.W))
  val uopTags              = Output(Vec(iq.numEntries, UInt(params.uop.uopIndexWidth.W)))
  val tags                 = Output(Vec(iq.numEntries, UInt(params.robIndexWidth.W)))
  val fuType               = Vec(iq.numEntries, Output(FUType()))
  val deqEntry             = Vec(iq.numDeq, Valid(new SelectedEntry(params, iq)))
  val othersEntryEnqSelVec = Vec(iq.numEnq, Output(UInt(iq.numOthers.W)))
}

/** Local controls for the same Data0 transaction as deq. No independent handshake. */
class IssueHints extends Bundle {
  val sameOwner   = Bool()
  val forwardMask = UInt(IssueParams.zeroLatencySources.size.W)
}

/** IssueQueue external interface. */
class IssueQueueIO(
  val params: BundleParams = BundleParams(),
  val iq:     IssueQueueParams,
) extends Bundle {
  val flush = Flipped(Valid(new RenameRedirect(params)))
  val enq   = Vec(iq.numEnq, Flipped(Decoupled(new ScheduleRequest(params))))

  val wakeUpFromWB = Vec(iq.wbWakeUpCount, Flipped(Valid(new WBWakeUp(params))))
  val wakeUpFromIQ = Vec(iq.wakeupSourceEXUIdx.size, Flipped(Valid(new IQWakeUp(params))))
  val data0Cancel  = Input(Vec(IssueParams.nEXU, Bool()))
  val ldCancel     = Vec(params.loadPipelineWidth, Flipped(new LoadCancel))

  val data0Resp   = Vec(iq.numDeq, Flipped(Valid(new IssueEntryResponse(params))))
  val data1Resp   = Vec(iq.numDeq, Flipped(Valid(new IssueEntryResponse(params))))
  val memFeedback = Option.when(iq.needsMemFeedback)(Input(Vec(iq.numDeq, new MemFeedbackPorts(params))))

  val wbBusyTableRead  = Vec(iq.numDeq, Input(new WBFUBusyTableReadBundle(IssueParams.wbBusyTableWidth)))
  val wbBusyTableWrite = Vec(iq.numDeq, Output(new WBFUBusyTableWriteBundle(IssueParams.wbBusyTableWidth)))

  /** Occupancy of this dequeue EXU's uncertain-latency slot; masks only candidates of the same FU. */
  val exuBusy = Vec(iq.numDeq, Input(UInt(FUType.Width.W)))

  val perf           = Output(new IssueQueuePerf(iq))
  val status         = Output(new IssueQueueStatus)
  val validCntDeqVec = Output(Vec(iq.numDeq, UInt(IssueParams.iqValidNumWidth.W)))

  val wakeupToIQ = Vec(iq.numDeq, Output(Valid(new IQWakeUp(params))))

  /** DataPath accepts every cycle; read conflicts and EXU rejection request retries through data0/data1Resp rather than
    * stalling here.
    */
  val hints = Output(Vec(iq.numDeq, new IssueHints))
  val deq   = MixedVec(
    iq.exus.map(e =>
      Decoupled(
        new IssueQueueIssueBundle(
          iq.issueBundleParams,
          ExecutionUnitParams(numRegSrc = params.numSrc),
          params,
          e.issueTransportShape,
        )
      )
    )
  )
}

/** Common Scheduler interface, with all EXU dimensions flattened by global exuIdx. Subclasses add memory-specific
  * inputs.
  */
class SchedulerIO(
  val params: BundleParams = BundleParams(),
  val schd:   SchedulerParams,
) extends Bundle {
  val flush = Flipped(Valid(new RenameRedirect(params)))

  val fromDispatch = Vec(schd.dispatchEnqPorts, Flipped(Decoupled(new ScheduleRequest(params))))

  val perf            = Output(MixedVec(schd.iqs.map(new IssueQueuePerf(_))))
  val writeBackWakeup = Vec(IssueParams.nIntWB + IssueParams.nFPWB, Flipped(Valid(new WBWakeUp(params))))

  /** Registered global IQ wakeup bus, indexed by exuIdx. */
  val wakeupIn  = Vec(IssueParams.nEXU, Flipped(Valid(new IQWakeUp(params))))
  val wakeupOut = Vec(IssueParams.nEXU, Valid(new IQWakeUp(params)))

  val fromDataPath     = Flipped(new DataPathToIQIO(params))
  val wbBusyTableRead  = Vec(IssueParams.nEXU, Input(new WBFUBusyTableReadBundle(IssueParams.wbBusyTableWidth)))
  val wbBusyTableWrite = Vec(IssueParams.nEXU, Output(new WBFUBusyTableWriteBundle(IssueParams.wbBusyTableWidth)))

  /** Uncertain-latency slot occupancy from EXUBlock, indexed by global exuIdx. */
  val exuBusy = Input(Vec(IssueParams.nEXU, UInt(FUType.Width.W)))

  val ldCancel = Vec(params.loadPipelineWidth, Flipped(new LoadCancel))

  val iqValidNumVec = Output(Vec(IssueParams.nEXU, UInt(IssueParams.iqValidNumWidth.W)))

  val hints = Output(Vec(schd.numDeqPorts, new IssueHints))
  val deq   = MixedVec(
    schd.deqEXUIdx.map(e =>
      Decoupled(
        new IssueQueueIssueBundle(
          Bundles.IssueQueueParams(IssueParams.maxEntries, Seq.empty),
          ExecutionUnitParams(numRegSrc = params.numSrc),
          params,
          IssueParams.exuByIndex(e).issueTransportShape,
        )
      )
    )
  )

}

/** MemScheduler extension for terminal LSU feedback and early load wakeup. */
class SchedulerMemIO(
  params: BundleParams,
  schd:   SchedulerParams,
) extends SchedulerIO(params, schd) {
  require(schd.schdType == MemScheduler, "memory scheduler IO requires MemScheduler parameters")

  val memFeedback = Input(Vec(IssueParams.memFeedbackEXUs.size, new MemFeedbackPorts(params)))
  val loadWakeup  = Input(Vec(params.loadPipelineWidth, Valid(new LoadWakeup(params))))
}

/* DataPath interfaces are defined in ansercore.backend.datapath.DataPathBundles. */
