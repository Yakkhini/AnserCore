/* Issue 域的接口 bundle。
 *
 * 全部 bundle 只依赖 chisel 与 backend/Bundles.scala，Scheduler/DataPath 的
 * 形状由 AnsIssueParams 在 elaboration 阶段决定。
 */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.mem._
import ansercore.backend.datapath.AnsDataPathToIqIO
import ansercore.backend.rename.AnsRenameRedirect

/** 写回唤醒：来自某个 PRF 写端口。 */
class AnsWbWakeUp(val params: BundleParams = BundleParams()) extends Bundle {
  val intWen = Bool()
  val fpWen  = Bool()
  val pdest  = UInt(params.physicalRegWidth.W)
}

/** IQ 推测唤醒 / 跨 IQ 唤醒。 */
class AnsIqWakeUp(val params: BundleParams = BundleParams()) extends Bundle {
  val robIdx         = UInt(params.robIndexWidth.W)
  val intWen         = Bool()
  val fpWen          = Bool()
  val pdest          = UInt(params.physicalRegWidth.W)
  val loadDependency = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))
  val is0Lat         = Bool()
  val rcDest         = Option.when(params.enableRegCache)(UInt(params.regCacheIndexWidth.W))
}

/** 单个源的跟踪状态。 */
class AnsSrcStatus(val params: BundleParams = BundleParams()) extends Bundle {
  val psrc              = UInt(params.physicalRegWidth.W)
  val srcType           = SrcType()
  val srcState          = SourceState()
  val dataSources       = DataSource()
  val srcLoadDependency = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))

  /** 生产者 ExeUnit 编号 + 1；0 表示已就绪但非 IQ 唤醒。 */
  val exuSources  = UInt(log2Ceil(params.maxExuCount + 1).W)
  val regCacheIdx = Option.when(params.enableRegCache)(UInt(params.regCacheIndexWidth.W))
}

/** 发射后的 2 位饱和计数器；data0/data1 按出口选响应，之后 Mem-IQ 按请求身份匹配反馈。
  *
  * 计数经过 afterDataPath（等待 LSU 终结反馈），到 saturated 停止；未发射时也使用 saturated。
  */
object AnsIssueTimer {
  final val width         = 2
  final val data0         = 0
  final val data1         = 1
  final val afterDataPath = 2
  final val saturated     = 3
}

/** 条目状态。 */
class AnsEntryStatus(
  val params: BundleParams = BundleParams(),
  val iq:     AnsIssueQueueParams,
) extends Bundle {
  val robIdx    = UInt(params.robIndexWidth.W)
  val fuType    = FuType()
  val srcStatus = Vec(params.numSrc, new AnsSrcStatus(params))
  val issued    = Bool()

  /** 曾经发射过；重试时仍为 true，与当前 issued 状态不同。 */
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
    this := 0.U.asTypeOf(this)
    instr             := in.instr
    fuOpType          := in.fuOpType
    immType            := in.immType
    imm                := in.imm
    pdest              := in.pdest
    intWen             := in.intWen
    fpWen              := in.fpWen
    commitSelfFlush    := in.commitSelfFlush
    ftqPtr             := in.ftqPtr
    ftqOffset          := in.ftqOffset
    robUopIdx          := in.robUopIdx
    robIdx             := in.robIdx
    fuType             := in.fuType
    psrc               := in.psrc
    srcType            := in.srcType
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

/** 一次发射选择的完整结果；条目与操作数元数据必须经过同一个选择器。
  *
  * 发射元数据包含当拍 IQ 命中，dependency 已为 data0 移位一次；迁移使用独立下一状态。
  */
class AnsSelectedEntry(val params: BundleParams, val iq: AnsIssueQueueParams) extends Bundle {
  val robIdx       = UInt(params.robIndexWidth.W)
  val fuType       = FuType()
  val payload      = new AnsIssuePayload(params, iq)
  val imm          = UInt(ImmPacking.width.W)
  val srcType      = Vec(params.numSrc, SrcType())
  val psrc         = Vec(params.numSrc, UInt(params.physicalRegWidth.W))
  val regCacheIdx  = Option.when(params.enableRegCache)(Vec(params.numSrc, UInt(params.regCacheIndexWidth.W)))
  val dataSources  = Vec(params.numSrc, DataSource())
  val exuSources   = Vec(params.numSrc, UInt(log2Ceil(params.maxExuCount + 1).W))
  val loadDependency = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))
  val isFirstIssue   = Bool()
  val cancel         = Bool()
}

class AnsIssueQueueStatus extends Bundle {
  val validCnt = UInt(AnsIssueParams.iqValidNumWidth.W)
}

/** Entries 与 IssueQueue 控制逻辑之间的接口。 */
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

/** IssueQueue 对外接口。 */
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

  /** 该出队口对应 EXU 的不确定延迟槽是否已占用；只屏蔽同 FU 的候选。 */
  val exuBusy = Vec(iq.numDeq, Input(UInt(FuType.width.W)))

  val status         = Output(new AnsIssueQueueStatus)
  val validCntDeqVec = Output(Vec(iq.numDeq, UInt(AnsIssueParams.iqValidNumWidth.W)))

  val wakeupToIQ = Vec(iq.numDeq, Output(Valid(new AnsIqWakeUp(params))))

  /** DataPath 必须逐拍接收；读口冲突/EXU 拒绝通过 data0/data1Resp 通知 IQ 重试，不在此停顿保持。 */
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

/** Scheduler 公共接口。所有 exu 维度都按全局 exuIdx 展平；访存专用输入由子类扩展。 */
class AnsSchedulerIO(
  val params: BundleParams = BundleParams(),
  val schd:   AnsSchedulerParams,
) extends Bundle {
  val flush = Flipped(Valid(new AnsRenameRedirect(params)))

  val fromDispatch = Vec(schd.dispatchEnqPorts, Flipped(Decoupled(new AnsScheduleRequest(params))))

  val writeBackWakeup = Vec(AnsIssueParams.nIntWb + AnsIssueParams.nFpWb, Flipped(Valid(new AnsWbWakeUp(params))))

  /** 全局 IQ 唤醒总线（已打一拍），按 exuIdx 索引。 */
  val wakeupIn  = Vec(AnsIssueParams.nExu, Flipped(Valid(new AnsIqWakeUp(params))))
  val wakeupOut = Vec(AnsIssueParams.nExu, Valid(new AnsIqWakeUp(params)))

  val fromDataPath     = Flipped(new AnsDataPathToIqIO(params))
  val wbBusyTableRead  = Vec(AnsIssueParams.nExu, Input(new WbFuBusyTableReadBundle(AnsIssueParams.wbBusyTableWidth)))
  val wbBusyTableWrite = Vec(AnsIssueParams.nExu, Output(new WbFuBusyTableWriteBundle(AnsIssueParams.wbBusyTableWidth)))

  /** 来自 ExuBlock 的不确定延迟槽 busy，按全局 exuIdx 索引。 */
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

/** MemScheduler 专用接口：LSU 终结反馈与 load 提前唤醒。 */
class AnsSchedulerMemIO(
  params: BundleParams,
  schd:   AnsSchedulerParams,
) extends AnsSchedulerIO(params, schd) {
  require(schd.schdType == AnsMemScheduler, "memory scheduler IO requires MemScheduler parameters")

  val memFeedback = Input(Vec(AnsIssueParams.memFeedbackExus.size, new AnsMemFeedbackPorts(params)))
  val loadWakeup  = Input(Vec(params.loadPipelineWidth, Valid(new AnsLoadWakeup(params))))
}

/* DataPath 的 IO/bundle 已迁移到 `ansercore.backend.datapath.AnsDataPathBundles`。 */
