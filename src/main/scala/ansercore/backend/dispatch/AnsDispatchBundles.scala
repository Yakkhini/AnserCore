/* Dispatch 与 ROB / LSQ / Scheduler 之间的接口 Bundle。
 *
 * Enq 类接口按对端视角声明方向（与香山 RobEnqIO/LsqEnqIO 一致），
 * Dispatch/CtrlBlock 例化时使用 Flipped；其余为无方向数据 Bundle。
 */
package ansercore.backend.dispatch

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._

/** LQ / SQ 条目号，同拍由 LsqEnqCtrl 返回。 */
class AnsLSIdx(val params: BundleParams = BundleParams()) extends Bundle {
  val lqIdx = UInt(params.queueIndexWidth.W)
  val sqIdx = UInt(params.queueIndexWidth.W)
}

/** Admission resource probe is independent of the final dispatch handshake. */
class AnsRobResourceReq(val params: BundleParams) extends Bundle {
  val ftqPtr     = new FtqPtr(params)
  val base       = UInt(params.pcWidth.W)
  val needTarget = Bool()
  val first      = Bool()
}

/** ROB sees retirement metadata and one normalized exception payload, never DynInst. */
class AnsRobAdmission(val params: BundleParams) extends Bundle {
  val robIdx                     = UInt(params.robIndexWidth.W)
  val robUopIdx                  = UInt(params.uop.uopIndexWidth.W)
  val group                      = new ansercore.backend.AnsRobGroupInfo(params.uop)
  val ftqPtr                     = new FtqPtr(params)
  val lastOffset                 = UInt(params.ftqOffsetWidth.W)
  val lastIsRvc                  = Bool()
  val needTarget                 = Bool()
  val commitType                 = CommitType()
  val exceptionBits              = UInt(params.exceptionBits.W)
  val trapValue                  = UInt(params.xlen.W)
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
    val derived = Set("lastOffset", "lastIsRvc", "needTarget", "trapValue", "isWfi")
    elements.foreach { case (name, data) => if (!derived(name)) data := in.elements(name) }
    lastOffset := in.commitFtqOffset
    val lastPc  = in.pc + ((in.commitFtqOffset - in.ftqOffset) << 1)
    lastIsRvc  := in.nextPc - lastPc === 2.U
    needTarget := FuType.isControlFlow(in.fuType) || (in.fuType === FuType.csr.U &&
      (in.fuOpType === CSROpType.mret || in.fuOpType === CSROpType.sret))
    isWfi      := in.fuType === FuType.csr.U && in.fuOpType === CSROpType.wfi
    val cause = ansercore.backend.exu.csr.AnsExceptionCause.code(in.exceptionBits)
    trapValue := Mux(
      cause === 2.U,
      Mux(in.instr(1, 0) === 3.U, in.instr, in.instr(15, 0)),
      Mux(
        cause === 3.U || (cause >= 8.U && cause <= 11.U),
        0.U,
        Mux(in.fetchFaultAddress.valid, in.fetchFaultAddress.bits, in.pc),
      ),
    )
  }
}

/** ROB 入队接口（ROB 视角）。 */
class AnsRobEnqIO(val params: BundleParams = BundleParams()) extends Bundle {
  val probe                = Input(Vec(params.renameWidth, Valid(new AnsRobResourceReq(params))))
  val canAcceptForDispatch = Output(Bool())
  val isEmpty              = Output(Bool())
  val needAlloc            = Input(Vec(params.renameWidth, Bool()))
  val req                  = Input(Vec(params.renameWidth, Valid(new AnsRobAdmission(params))))
}

/** LSQ 入队接口（LSQ 视角）。 */
class AnsLsqEnqIO(val params: BundleParams = BundleParams()) extends Bundle {
  val canAccept = Output(Bool())
  val needAlloc = Input(Vec(params.renameWidth, UInt(2.W)))
  val req       = Input(Vec(params.renameWidth, Valid(new DynInst(params))))
  val iqAccept  = Input(Vec(params.renameWidth, Bool()))
  val resp      = Output(Vec(params.renameWidth, new AnsLSIdx(params)))
}

/** LsqEnqCtrl -> LSQ：打一拍后的入队请求（不含 LSQ 返回的 canAccept/resp）。 */
class AnsLsqAllocation(val params: BundleParams)              extends Bundle {
  val robIdx                     = UInt(params.robIndexWidth.W)
  val robUopIdx                  = UInt(params.uop.uopIndexWidth.W)
  val lqIdx                      = UInt(params.queueIndexWidth.W)
  val sqIdx                      = UInt(params.queueIndexWidth.W)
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
class AnsLsqEnqOut(val params: BundleParams = BundleParams()) extends Bundle {
  val req = Vec(params.renameWidth, Valid(new AnsLsqAllocation(params)))
}

/** MemBlock -> Dispatch：提交释放与取消释放计数。 */
class AnsMemToDispatchBundle(val params: BundleParams = BundleParams()) extends Bundle {
  private val countWidth = log2Up(params.commitWidth + 1)
  val lcommit            = UInt(countWidth.W)
  val scommit            = UInt(countWidth.W)
  val lqCancelCnt        = UInt(log2Ceil(AnsDispatchParams.lqEntries + 1).W)
  val sqCancelCnt        = UInt(log2Ceil(AnsDispatchParams.sqEntries + 1).W)
}

/** Scheduler 唤醒向量中的单个唤醒事件。 */
class AnsIQWakeUpBundle(val params: BundleParams = BundleParams()) extends Bundle {
  val rfWen          = Bool()
  val fpWen          = Bool()
  val pdest          = UInt(params.physicalRegWidth.W)
  val rcDest         = UInt(params.regCacheIndexWidth.W)
  val is0Lat         = Bool()
  val loadDependency = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))
}

/** 三类 Scheduler 的唤醒向量。 */
class AnsIQWakeUpVec(val params: BundleParams = BundleParams()) extends Bundle {
  val wakeUpInt = Vec(AnsDispatchParams.nIntWakeUp, Valid(new AnsIQWakeUpBundle(params)))
  val wakeUpFp  = Vec(AnsDispatchParams.nFpWakeUp, Valid(new AnsIQWakeUpBundle(params)))
  val wakeUpMem = Vec(AnsDispatchParams.nMemWakeUp, Valid(new AnsIQWakeUpBundle(params)))
}

/** Dispatch 调试镜像。 */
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
