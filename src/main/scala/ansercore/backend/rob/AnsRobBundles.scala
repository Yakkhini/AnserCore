package ansercore.backend.rob

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.{AnsRobGroupInfo, AnsSnapshotPoint}
import ansercore.backend.exu.csr._
import ansercore.backend.dispatch.AnsRobEnqIO
import ansercore.backend.rename.{AnsRabCommitIO, AnsRenameRedirect}

/** Metadata is per compressed group; destination mappings live in the RAB. */
class AnsRobEntry(val params: BundleParams = BundleParams()) extends Bundle {
  val valid         = Bool()
  // Only the wrap generation is stored; the seven slot bits belong to the bank/row address.
  val allocFlag     = Bool()
  val ftqPtr        = new FtqPtr(params)
  val ftqOffset     = UInt(params.ftqOffsetWidth.W)
  val commitType    = CommitType()
  val group         = new AnsRobGroupInfo(params.uop)
  val enqueuedUops  = UInt(params.uop.uopCountWidth.W)
  val pendingWB     = UInt(params.uop.wbCountWidth.W)
  val faultFinal    = Bool()
  val realDestSize  = UInt(params.uop.archDestCountWidth.W)
  val fpWen         = Bool()
  val wflags        = Bool()
  val fflags        = UInt(5.W)
  val mmio          = Bool()
  val flushPipe     = Bool()
  val blockBackward = Bool()
  val isWfi         = Bool()

  def numUops: UInt       = group.numUops
  def retireCount: UInt   = group.retireCount
  def allEnqueued: Bool   = enqueuedUops === group.numUops
  def isWritebacked: Bool = allEnqueued && pendingWB === 0.U
  def faultReady: Bool    = allEnqueued && (faultFinal || pendingWB === 0.U)
  val needFlush           = Bool()
  val lastIsRvc           = Bool()
  val targetSlot          = Valid(UInt(5.W))
}

/** A captured row carries completion summaries, but no replicated PC or physical slot index. */
class AnsRobCommitEntry(params: BundleParams) extends AnsRobEntry(params) {
  val normalReady                                             = Bool()
  val readyForFault                                           = Bool()
  def fromStored(entry: AnsRobEntry, targetReady: Bool): Unit = {
    elements.foreach { case (name, data) => entry.elements.get(name).foreach(data := _) }
    normalReady   := entry.isWritebacked && (!entry.targetSlot.valid || targetReady)
    readyForFault := entry.faultReady
  }
}

/** Full identity is reconstructed from the stored generation and the addressed physical slot. */
class AnsRobEntryView(params: BundleParams = BundleParams()) extends AnsRobEntry(params) {
  val robIdx                                          = UInt(params.robIndexWidth.W)
  def fromStored(entry: AnsRobEntry, ptr: UInt): Unit = {
    elements.foreach { case (name, data) =>
      if (name != "robIdx") data := entry.elements(name)
    }
    robIdx := ptr
  }
  def isMemory: Bool                                  =
    commitType === CommitType.load.U || commitType === CommitType.store.U || commitType === CommitType.atomic.U
}

class AnsRobCommitInfo(val params: BundleParams = BundleParams()) extends Bundle {
  val ftqPtr                                  = new FtqPtr(params)
  val ftqOffset                               = UInt(params.ftqOffsetWidth.W)
  val realDestSize                            = UInt(params.uop.archDestCountWidth.W)
  val retireCount                             = UInt(params.uop.retireCountWidth.W)
  val commitType                              = CommitType()
  val fpWen                                   = Bool()
  val wflags                                  = Bool()
  val fflags                                  = UInt(5.W)
  def fromEntry(entry: AnsRobEntryView): Unit =
    elements.foreach { case (name, data) =>
      data := (if (name == "retireCount") entry.retireCount else entry.elements(name))
    }
}

class AnsRobWalkInfo(val params: BundleParams)                           extends Bundle {
  val realDestSize = UInt(params.uop.archDestCountWidth.W)
}
class AnsRobCommitIO(val params: BundleParams, val config: AnsRobParams) extends Bundle {
  val base        = UInt(params.robIndexWidth.W)
  val isCommit    = Bool()
  val commitValid = Vec(config.commitWidth, Bool())
  val info        = Vec(config.commitWidth, new AnsRobCommitInfo(params))
  val isWalk      = Bool()
  val walkValid   = Vec(config.walkWidth, Bool())
  val walkInfo    = Vec(config.walkWidth, new AnsRobWalkInfo(params))
}

/** Port capabilities are elaboration-time choices; only supported fields cross registers. */
final case class AnsRobWbShape(
  fault:      Boolean = true,
  finalFault: Boolean = true,
  replay:     Boolean = true,
  flush:      Boolean = true,
  next:       Boolean = true,
  flags:      Boolean = true,
  mmio:       Boolean = true,
)
object AnsRobWbShape   {
  val integer  = AnsRobWbShape(false, false, false, false, false, false, false)
  val branch   = integer.copy(next = true)
  val floating = integer.copy(flags = true)
  val control  = integer.copy(fault = true, flush = true, next = true)
  val load     = integer.copy(fault = true, replay = true, mmio = true)
  val store    = load.copy(finalFault = true, flush = true)
  val backend  = Seq(
    integer,
    integer,
    integer,
    integer,
    integer,
    branch,
    floating,
    floating,
    floating,
    control,
    load,
    load,
    store,
    store,
  )
}
class AnsRobWriteback(val params: BundleParams = BundleParams(), val shape: AnsRobWbShape = AnsRobWbShape())
    extends Bundle     {
  val robIdx                              = UInt(params.robIndexWidth.W)
  val robUopIdx                           = UInt(params.uop.uopIndexWidth.W)
  val completionIdx                       = UInt(params.uop.completionIndexWidth.W)
  val faultFinalField                     = Option.when(shape.finalFault)(Bool())
  val exceptionField                      = Option.when(shape.fault)(UInt(params.exceptionBits.W))
  // CSR successor and tval are mutually exclusive. Other shapes have only their required payload.
  val value                               = Option.when(shape.fault || shape.next)(UInt(params.xlen.W))
  val replayField                         = Option.when(shape.replay)(Bool())
  val flushField                          = Option.when(shape.flush)(Bool())
  val nextValid                           = Option.when(shape.next && shape.fault)(Bool())
  val flagsField                          = Option.when(shape.flags)(Valid(UInt(5.W)))
  val mmioField                           = Option.when(shape.mmio)(Bool())
  def exceptionBits: UInt                 = exceptionField.getOrElse(0.U(params.exceptionBits.W))
  def trapValue: UInt                     = value.getOrElse(0.U(params.xlen.W))
  def replayInst: Bool                    = replayField.getOrElse(false.B)
  def faultFinal: Bool                    = faultFinalField.getOrElse(exceptionBits.orR || replayInst)
  def flushPipe: Bool                     = flushField.getOrElse(false.B)
  def writeFflags: Bool                   = flagsField.map(_.valid).getOrElse(false.B)
  def fflags: UInt                        = flagsField.map(_.bits).getOrElse(0.U(5.W))
  def mmio: Bool                          = mmioField.getOrElse(false.B)
  def resolvedNextPc: Valid[UInt]         = {
    val v = Wire(Valid(UInt(params.pcWidth.W)))
    v.valid := nextValid.getOrElse(shape.next.B)
    v.bits  := value.getOrElse(0.U)
    v
  }
  def fromFull(in: AnsRobWriteback): Unit = {
    robIdx := in.robIdx; robUopIdx := in.robUopIdx; completionIdx := in.completionIdx
    faultFinalField.foreach(_ := in.faultFinal)
    exceptionField.foreach(_ := in.exceptionBits)
    value.foreach(_ := in.trapValue)
    replayField.foreach(_ := in.replayInst); flushField.foreach(_ := in.flushPipe)
    nextValid.foreach(_ := in.nextValid.getOrElse(false.B))
    flagsField.foreach { f => f.valid := in.writeFflags; f.bits := in.fflags }
    mmioField.foreach(_ := in.mmio)
  }
}
object AnsRobWriteback {
  def ports(params: BundleParams, count: Int) = MixedVec(
    (if (count == 14) AnsRobWbShape.backend else Seq.fill(count)(AnsRobWbShape())).map(new AnsRobWriteback(params, _))
  )
}

class AnsRobLsqIO(val config: AnsRobParams) extends Bundle {
  val lcommit    = Output(UInt(config.commitCountWidth.W))
  val scommit    = Output(UInt(config.commitCountWidth.W))
  val deqCount   = Output(UInt(config.commitCountWidth.W))
  val pendingPtr = Output(new AnsRobPtr(config))
  val mmioBusy   = Input(Bool())
}

class AnsRobCsrIO(val params: BundleParams = BundleParams()) extends Bundle {
  val interrupt          = Input(Valid(new AnsInterruptInfo))
  val trap               = Decoupled(new AnsTrapRequest(params))
  val target             = Flipped(Decoupled(new AnsTrapResponse(params)))
  val wfiEvent           = Input(Bool())
  val criticalErrorState = Input(Bool())
  val fflags             = Output(Valid(UInt(5.W)))
  val dirtyFs            = Output(Bool())
  val retiredInstr       = Output(UInt(params.uop.retiredWidth(params.commitWidth).W))
}

class AnsRobExceptionInfo(val params: BundleParams = BundleParams()) extends Bundle {
  val robIdx        = UInt(params.robIndexWidth.W)
  val exceptionBits = UInt(params.exceptionBits.W)
  val robUopIdx     = UInt(params.uop.uopIndexWidth.W)
  val completionIdx = UInt(params.uop.completionIndexWidth.W)
  val faultFinal    = Bool()
  val trapValue     = UInt(params.xlen.W)
  val replayInst    = Bool()
  val flushPipe     = Bool()
}

class AnsBranchRedirect(val params: BundleParams) extends Bundle {
  val robIdx    = UInt(params.robIndexWidth.W)
  val ftqPtr    = new FtqPtr(params)
  val ftqOffset = UInt(params.ftqOffsetWidth.W)
  val target    = UInt(params.pcWidth.W)
}

/** Precise flush candidate; branch candidates use the same control payload. */
class AnsRobFlushInfo(val params: BundleParams = BundleParams()) extends Bundle {
  val robIdx      = UInt(params.robIndexWidth.W)
  val ftqPtr      = new FtqPtr(params)
  val ftqOffset   = UInt(params.ftqOffsetWidth.W)
  val ftqValid    = Bool()
  val target      = UInt(params.pcWidth.W)
  val flushItself = Bool()
  val replayInst  = Bool()
  val isInterrupt = Bool()
}

class AnsRobDebugIO(val params: BundleParams, val config: AnsRobParams) extends Bundle {
  val occupancy    = UInt(config.occupancyWidth.W)
  val enqPtr       = new AnsRobPtr(config)
  val head         = new AnsRobEntryView(params)
  val rabOccupancy = UInt(config.rabPtrWidth.W)
  val rabPending   = UInt(config.rabPtrWidth.W)
  val recovering   = Bool()
}

class AnsRobIO(val params: BundleParams, val config: AnsRobParams) extends Bundle {
  val pcRead          = Vec(4, new ansercore.backend.datapath.AnsPcTargetReadPort(params))
  val nonSpecBusy     = Input(Bool())
  val bootPc          = Input(Valid(UInt(params.pcWidth.W)))
  val flushAccepted   = Input(Bool())
  val precisePending  = Output(Bool())
  val nonSpecHead     = Output(Valid(UInt(params.robIndexWidth.W)))
  val enq             = new AnsRobEnqIO(params)
  val writeback       = Input(
    MixedVec(
      (if (config.writebackPorts == 14) AnsRobWbShape.backend else Seq.fill(config.writebackPorts)(AnsRobWbShape()))
        .map(s => Valid(new AnsRobWriteback(params, s)))
    )
  )
  val redirectIn      = Input(Valid(new AnsRenameRedirect(params)))
  val snapshotCapture = Output(Valid(new AnsSnapshotPoint(params, config)))
  val snapshotRestore = Input(Valid(new AnsSnapshotPoint(params, config)))
  val restore         = Output(Bool())
  val restoreDone     = Input(Bool())
  val walkApplied     = Input(Bool())
  val recovering      = Output(Bool())
  val rabCommits      = Output(new AnsRabCommitIO(params))
  val commits         = Output(new AnsRobCommitIO(params, config))
  val flushOut        = Output(Valid(new AnsRobFlushInfo(params)))
  val lsq             = new AnsRobLsqIO(config)
  val csr             = new AnsRobCsrIO(params)
  val robDeqPtr       = Output(new AnsRobPtr(config))
  val debug           = Output(new AnsRobDebugIO(params, config))
}

/** Shared by Bank and ExceptionGen; completion identity breaks equal-cause ties deterministically. */
private[rob] object AnsRobFaultSelection {
  def prefer(bits: UInt, uop: UInt, event: UInt, oldBits: UInt, oldUop: UInt, oldEvent: UInt): Bool = {
    val rank    = AnsExceptionCause.rank(bits)
    val oldRank = AnsExceptionCause.rank(oldBits)
    bits.orR && (!oldBits.orR || rank < oldRank ||
      (rank === oldRank && (uop < oldUop || (uop === oldUop && event < oldEvent))))
  }
}
