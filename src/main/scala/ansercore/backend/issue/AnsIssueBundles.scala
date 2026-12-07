/* Issue-domain interface bundles depend on Chisel and backend/Bundles.scala. AnsIssueParams determines
 * Scheduler/DataPath dimensions at elaboration.
 */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.mem._
import ansercore.backend.datapath.AnsDataPathToIqIO
import ansercore.backend.rename.AnsRenameRedirect

/** Writeback wakeup from a PRF write port. */
class AnsWbWakeUp(val params: BundleParams = BundleParams()) extends Bundle {
  val intWen = Bool()
  val fpWen  = Bool()
  val pdest  = UInt(params.physicalRegWidth.W)
}

/** Speculative IQ wakeup, including wakeup across IQs. */
class AnsIqWakeUp(val params: BundleParams = BundleParams()) extends Bundle {
  val robIdx         = UInt(params.robIndexWidth.W)
  val intWen         = Bool()
  val fpWen          = Bool()
  val pdest          = UInt(params.physicalRegWidth.W)
  val loadDependency = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))
  val is0Lat         = Bool()
  val rcDest         = Option.when(params.enableRegCache)(UInt(params.regCacheIndexWidth.W))
}

/** Tracking state for one source. */
class AnsSrcStatus(val params: BundleParams = BundleParams()) extends Bundle {
  val psrc              = UInt(params.physicalRegWidth.W)
  val srcType           = SrcType()
  val srcState          = SourceState()
  val dataSources       = DataSource()
  val srcLoadDependency = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))

  /** Producer ExeUnit index plus one; zero means ready without an IQ wakeup source. */
  val exuSources  = UInt(log2Ceil(params.maxExuCount + 1).W)
  val regCacheIdx = Option.when(params.enableRegCache)(UInt(params.regCacheIndexWidth.W))
}

/** Two-bit saturating post-issue counter. data0/data1 select responses by dequeue port; afterward Mem-IQ matches
  * feedback by request identity. The count passes afterDataPath while awaiting terminal LSU feedback and stops at
  * saturated, also used when not issued.
  */
object AnsIssueTimer {
  final val width         = 2
  final val data0         = 0
  final val data1         = 1
  final val afterDataPath = 2
  final val saturated     = 3
}

/** Entry state. */
class AnsEntryStatus(
  val params: BundleParams = BundleParams(),
  val iq:     AnsIssueQueueParams,
) extends Bundle {
  val robIdx    = UInt(params.robIndexWidth.W)
  val fuType    = FuType()
  val srcStatus = Vec(params.numSrc, new AnsSrcStatus(params))
  val issued    = Bool()

  /** Entry has issued at least once; remains true during retries, unlike current issued state. */
  val hasIssued  = Bool()
  val issueTimer = UInt(AnsIssueTimer.width.W)
  val deqPortIdx = UInt(math.max(1, log2Ceil(iq.numDeq)).W)

  def srcReady: Bool = VecInit(srcStatus.map { src =>
    !SrcType.isRegister(src.srcType) || SourceState.isReady(src.srcState)
  }).asUInt.andR

  def canIssue: Bool = srcReady && !issued
}

class AnsScheduleRequest(val params: BundleParams) extends Bundle {
  val instr                      = UInt(params.instructionWidth.W)
  val fuOpType                   = FuOpType()
  val immType                    = ImmType()
  val imm                        = UInt(ImmPacking.width.W)
  val pdest                      = UInt(params.physicalRegWidth.W)
  val intWen                     = Bool(); val fpWen                         = Bool()
  val commitSelfFlush            = Bool()
  val ftqPtr                     = new FtqPtr(params)
  val ftqOffset                  = UInt(params.ftqOffsetWidth.W)
  val robUopIdx                  = UInt(params.uop.uopIndexWidth.W)
  val lqIdx                      = UInt(params.queueIndexWidth.W); val sqIdx = UInt(params.queueIndexWidth.W)
  val robIdx                     = UInt(params.robIndexWidth.W); val fuType  = FuType()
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
class AnsIssuePayload(val params: BundleParams, val iq: AnsIssueQueueParams = AnsIssueParams.allIQs.head)
    extends Bundle {
  private val control = iq.fuTypes.exists(f => f == FuType.csr || f == FuType.fence)
  private val alu     = iq.fuTypes.contains(FuType.alu)
  private val branch  = iq.fuTypes.exists(f => f == FuType.brh || f == FuType.jmp)
  val raw             = Option.when(control)(UInt(params.instructionWidth.W))
  val usesPcField     = Option.when(alu && !control)(Bool())
  val rm              = Option.when(iq.isFp)(UInt(3.W))
  val aqrl            =
    Option.when(iq.fuTypes.contains(FuType.mou) && !iq.exus.forall(_.memRole.contains(AnsStoreData)))(UInt(2.W))
  val fuOpType        = FuOpType()
  val immType         = ImmType()
  val pdest           = UInt(params.physicalRegWidth.W)
  val intWen          = Bool()
  val fpWen           = Bool()
  val commitSelfFlush = Bool()
  val anchor          = Option.when(alu || branch)(new ansercore.backend.datapath.AnsPcAnchor(params))
  val isRvcField      = Option.when(branch)(Bool())
  val robUopIdx       = UInt(params.uop.uopIndexWidth.W)
  val lqIndex         = Option.when(iq.isMem)(UInt(params.queueIndexWidth.W))
  val sqIndex         = Option.when(iq.isMem)(UInt(params.queueIndexWidth.W))

  def ftqPtr: FtqPtr                        = anchor.map(_.ftqPtr).getOrElse(0.U.asTypeOf(new FtqPtr(params)))
  def ftqOffset: UInt                       = anchor.map(_.ftqOffset).getOrElse(0.U(params.ftqOffsetWidth.W))
  def instIsRvc: Bool                       = isRvcField.getOrElse(false.B)
  def lqIdx: UInt                           = lqIndex.getOrElse(0.U(params.queueIndexWidth.W))
  def sqIdx: UInt                           = sqIndex.getOrElse(0.U(params.queueIndexWidth.W))
  // Combinational compatibility view; only the named fields above occupy IQ storage.
  def instr: UInt                           = raw.getOrElse(
    Mux(usesPcField.getOrElse(false.B), "h17".U(32.W), 0.U(32.W)) |
      (rm.getOrElse(0.U(3.W)) << 12) | (aqrl.getOrElse(0.U(2.W)) << 25)
  )
  def fromDyn(in: AnsScheduleRequest): Unit = {
    fuOpType  := in.fuOpType; immType := in.immType; pdest         := in.pdest
    intWen    := in.intWen; fpWen     := in.fpWen; commitSelfFlush := in.commitSelfFlush
    robUopIdx := in.robUopIdx
    raw.foreach(_ := in.instr)
    usesPcField.foreach(_ := in.instr(6, 0) === "h17".U)
    rm.foreach(_ := in.instr(14, 12)); aqrl.foreach(_ := in.instr(26, 25))
    anchor.foreach { a => a.ftqPtr := in.ftqPtr; a.ftqOffset := in.ftqOffset }
    isRvcField.foreach(_ := in.instr(1, 0) =/= 3.U)
    lqIndex.foreach(_ := in.lqIdx); sqIndex.foreach(_ := in.sqIdx)
  }
}

class AnsEntryBundle(
  val params: BundleParams = BundleParams(),
  val iq:     AnsIssueQueueParams,
) extends Bundle {
  val status  = new AnsEntryStatus(params, iq)
  val imm     = UInt(ImmPacking.width.W)
  val payload = new AnsIssuePayload(params, iq)
}

/** Complete issue selection result. Entry and operand metadata must use the same selector. Issue metadata includes
  * current IQ hits and dependencies aged once for data0; migration uses a separate next state.
  */
class AnsSelectedEntry(val params: BundleParams, val iq: AnsIssueQueueParams) extends Bundle {
  val robIdx         = UInt(params.robIndexWidth.W)
  val fuType         = FuType()
  val payload        = new AnsIssuePayload(params, iq)
  val imm            = UInt(ImmPacking.width.W)
  val srcType        = Vec(params.numSrc, SrcType())
  val psrc           = Vec(params.numSrc, UInt(params.physicalRegWidth.W))
  val regCacheIdx    = Option.when(params.enableRegCache)(Vec(params.numSrc, UInt(params.regCacheIndexWidth.W)))
  val dataSources    = Vec(params.numSrc, DataSource())
  val exuSources     = Vec(params.numSrc, UInt(log2Ceil(params.maxExuCount + 1).W))
  val loadDependency = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))
  val isFirstIssue   = Bool()
  val cancel         = Bool()
}

class AnsIssueQueueStatus extends Bundle {
  val validCnt = UInt(AnsIssueParams.iqValidNumWidth.W)
}

/** Interface between Entries and IssueQueue control. */
class AnsEntriesIO(
  val params: BundleParams = BundleParams(),
  val iq:     AnsIssueQueueParams,
) extends Bundle {
  val flush = Input(Valid(new AnsRenameRedirect(params)))

  val enq = Vec(iq.numEnq, Flipped(Valid(new AnsEntryBundle(params, iq))))

  val wakeUpFromWB = Vec(iq.wbWakeUpCount, Flipped(Valid(new AnsWbWakeUp(params))))
  val wakeUpFromIQ = Vec(iq.wakeupSourceExuIdx.size, Flipped(Valid(new AnsIqWakeUp(params))))
  val data0Cancel  = Input(Vec(AnsIssueParams.nExu, Bool()))
  val ldCancel     = Vec(params.loadPipelineWidth, Flipped(new LoadCancel))

  val enqWakeUpWB1    = Vec(iq.wbWakeUpCount, Flipped(Valid(new AnsWbWakeUp(params))))
  val enqWakeUpIQ1    = Vec(iq.wakeupSourceExuIdx.size, Flipped(Valid(new AnsIqWakeUp(params))))
  val enqLdCancel1    = Input(Vec(params.loadPipelineWidth, new LoadCancel))
  val enqData0Cancel1 = Input(Vec(AnsIssueParams.nExu, Bool()))

  val data0Resp   = Vec(iq.numDeq, Flipped(Valid(new IssueEntryResponse(params))))
  val data1Resp   = Vec(iq.numDeq, Flipped(Valid(new IssueEntryResponse(params))))
  val memFeedback = Option.when(iq.needsMemFeedback)(Input(Vec(iq.numDeq, new AnsMemFeedbackPorts(params))))

  val deqReady             = Vec(iq.numDeq, Input(Bool()))
  val deqSelOH             = Vec(iq.numDeq, Flipped(Valid(UInt(iq.numEntries.W))))
  val enqEntryOldestSel    = Vec(iq.numDeq, Flipped(Valid(UInt(iq.numEnq.W))))
  val othersEntryOldestSel = Vec(iq.numDeq, Flipped(Valid(UInt(iq.numOthers.W))))

  val enqEntryEnqReady = Vec(iq.numEnq, Output(Bool()))

  val valid                = Output(UInt(iq.numEntries.W))
  val issued               = Output(UInt(iq.numEntries.W))
  val canIssue             = Output(UInt(iq.numEntries.W))
  val fuType               = Vec(iq.numEntries, Output(FuType()))
  val deqEntry             = Vec(iq.numDeq, Valid(new AnsSelectedEntry(params, iq)))
  val othersEntryEnqSelVec = Vec(iq.numEnq, Output(UInt(iq.numOthers.W)))
}

/** IssueQueue external interface. */
class AnsIssueQueueIO(
  val params: BundleParams = BundleParams(),
  val iq:     AnsIssueQueueParams,
) extends Bundle {
  val flush = Flipped(Valid(new AnsRenameRedirect(params)))
  val enq   = Vec(iq.numEnq, Flipped(Decoupled(new AnsScheduleRequest(params))))

  val wakeUpFromWB = Vec(iq.wbWakeUpCount, Flipped(Valid(new AnsWbWakeUp(params))))
  val wakeUpFromIQ = Vec(iq.wakeupSourceExuIdx.size, Flipped(Valid(new AnsIqWakeUp(params))))
  val data0Cancel  = Input(Vec(AnsIssueParams.nExu, Bool()))
  val ldCancel     = Vec(params.loadPipelineWidth, Flipped(new LoadCancel))

  val data0Resp   = Vec(iq.numDeq, Flipped(Valid(new IssueEntryResponse(params))))
  val data1Resp   = Vec(iq.numDeq, Flipped(Valid(new IssueEntryResponse(params))))
  val memFeedback = Option.when(iq.needsMemFeedback)(Input(Vec(iq.numDeq, new AnsMemFeedbackPorts(params))))

  val wbBusyTableRead  = Vec(iq.numDeq, Input(new WbFuBusyTableReadBundle(AnsIssueParams.wbBusyTableWidth)))
  val wbBusyTableWrite = Vec(iq.numDeq, Output(new WbFuBusyTableWriteBundle(AnsIssueParams.wbBusyTableWidth)))

  /** Occupancy of this dequeue EXU's uncertain-latency slot; masks only candidates of the same FU. */
  val exuBusy = Vec(iq.numDeq, Input(UInt(FuType.width.W)))

  val status         = Output(new AnsIssueQueueStatus)
  val validCntDeqVec = Output(Vec(iq.numDeq, UInt(AnsIssueParams.iqValidNumWidth.W)))

  val wakeupToIQ = Vec(iq.numDeq, Output(Valid(new AnsIqWakeUp(params))))

  /** DataPath accepts every cycle; read conflicts and EXU rejection request retries through data0/data1Resp rather than
    * stalling here.
    */
  val deq = MixedVec(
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
class AnsSchedulerIO(
  val params: BundleParams = BundleParams(),
  val schd:   AnsSchedulerParams,
) extends Bundle {
  val flush = Flipped(Valid(new AnsRenameRedirect(params)))

  val fromDispatch = Vec(schd.dispatchEnqPorts, Flipped(Decoupled(new AnsScheduleRequest(params))))

  val writeBackWakeup = Vec(AnsIssueParams.nIntWb + AnsIssueParams.nFpWb, Flipped(Valid(new AnsWbWakeUp(params))))

  /** Registered global IQ wakeup bus, indexed by exuIdx. */
  val wakeupIn  = Vec(AnsIssueParams.nExu, Flipped(Valid(new AnsIqWakeUp(params))))
  val wakeupOut = Vec(AnsIssueParams.nExu, Valid(new AnsIqWakeUp(params)))

  val fromDataPath     = Flipped(new AnsDataPathToIqIO(params))
  val wbBusyTableRead  = Vec(AnsIssueParams.nExu, Input(new WbFuBusyTableReadBundle(AnsIssueParams.wbBusyTableWidth)))
  val wbBusyTableWrite = Vec(AnsIssueParams.nExu, Output(new WbFuBusyTableWriteBundle(AnsIssueParams.wbBusyTableWidth)))

  /** Uncertain-latency slot occupancy from ExuBlock, indexed by global exuIdx. */
  val exuBusy = Input(Vec(AnsIssueParams.nExu, UInt(FuType.width.W)))

  val ldCancel = Vec(params.loadPipelineWidth, Flipped(new LoadCancel))

  val IQValidNumVec = Output(Vec(AnsIssueParams.nExu, UInt(AnsIssueParams.iqValidNumWidth.W)))

  val deq = MixedVec(
    schd.deqExuIdx.map(e =>
      Decoupled(
        new IssueQueueIssueBundle(
          IssueQueueParams(AnsIssueParams.maxEntries, Seq.empty),
          ExecutionUnitParams(numRegSrc = params.numSrc),
          params,
          AnsIssueParams.exuByIndex(e).issueTransportShape,
        )
      )
    )
  )

}

/** MemScheduler extension for terminal LSU feedback and early load wakeup. */
class AnsSchedulerMemIO(
  params: BundleParams,
  schd:   AnsSchedulerParams,
) extends AnsSchedulerIO(params, schd) {
  require(schd.schdType == AnsMemScheduler, "memory scheduler IO requires MemScheduler parameters")

  val memFeedback = Input(Vec(AnsIssueParams.memFeedbackExus.size, new AnsMemFeedbackPorts(params)))
  val loadWakeup  = Input(Vec(params.loadPipelineWidth, Valid(new AnsLoadWakeup(params))))
}

/* DataPath interfaces are defined in ansercore.backend.datapath.AnsDataPathBundles. */
