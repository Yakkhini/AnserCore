package ansercore.backend.rob

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.dispatch.AnsRobEnqIO
import ansercore.backend.rename.{AnsRabCommitIO, AnsRenameRedirect}

/** Metadata is per compressed group; destination mappings live in the RAB. */
class AnsRobEntry(val params: BundleParams = BundleParams()) extends Bundle {
  private val countWidth = log2Ceil(params.renameWidth + 1)
  val valid              = Bool()
  val robIdx             = UInt(params.robIndexWidth.W)
  val instr              = UInt(params.instructionWidth.W)
  val pc                 = UInt(params.pcWidth.W)
  val nextPc             = UInt(params.pcWidth.W)
  val exceptionBits      = UInt(params.exceptionBits.W)
  val trapValue          = UInt(params.xlen.W)
  val ftqPtr             = new FtqPtr(params)
  val ftqOffset          = UInt(params.ftqOffsetWidth.W)
  val firstFtqOffset     = UInt(params.ftqOffsetWidth.W)
  val commitType         = CommitType()
  val instrSize          = UInt(countWidth.W)
  val received           = UInt(params.renameWidth.W)
  val expected           = UInt((2 * params.renameWidth).W)
  val completed          = UInt((2 * params.renameWidth).W)
  val realDestSize       = UInt(countWidth.W)
  val retireCount        = UInt(log2Ceil(2 * params.renameWidth + 1).W)
  val fpWen              = Bool()
  val wflags             = Bool()
  val fflags             = UInt(5.W)
  val mmio               = Bool()
  val replayInst         = Bool()
  val flushPipe          = Bool()
  val flushTarget        = Valid(UInt(params.pcWidth.W))
  val waitForward        = Bool()
  val blockBackward      = Bool()
  val interruptSafe      = Bool()
  val isWfi              = Bool()
  val isMemory           = Bool()

  def receivedUops: UInt  = PopCount(received)
  def uopNum: UInt        = PopCount(expected & ~completed)
  def allEnqueued: Bool   = receivedUops === instrSize
  def isWritebacked: Bool = allEnqueued && uopNum === 0.U
  def needFlush: Bool     = exceptionBits.orR || replayInst || flushPipe
}

class AnsRobCommitInfo(val params: BundleParams = BundleParams()) extends Bundle {
  val robIdx       = UInt(params.robIndexWidth.W)
  val ftqPtr       = new FtqPtr(params)
  val ftqOffset    = UInt(params.ftqOffsetWidth.W)
  val instrSize    = UInt(log2Ceil(params.renameWidth + 1).W)
  val realDestSize = UInt(log2Ceil(params.renameWidth + 1).W)
  val retireCount  = UInt(log2Ceil(2 * params.renameWidth + 1).W)
  val commitType   = CommitType()
  val fpWen        = Bool()
  val wflags       = Bool()
  val fflags       = UInt(5.W)
  val mmio         = Bool()

  def fromEntry(entry: AnsRobEntry): Unit = {
    robIdx       := entry.robIdx
    ftqPtr       := entry.ftqPtr
    ftqOffset    := entry.ftqOffset
    instrSize    := entry.instrSize
    realDestSize := entry.realDestSize
    retireCount  := entry.retireCount
    commitType   := entry.commitType
    fpWen        := entry.fpWen
    wflags       := entry.wflags
    fflags       := entry.fflags
    mmio         := entry.mmio
  }
}

class AnsRobCommitIO(val params: BundleParams, val config: AnsRobParams) extends Bundle {
  val isCommit    = Bool()
  val commitValid = Vec(config.commitWidth, Bool())
  val info        = Vec(config.commitWidth, new AnsRobCommitInfo(params))
  val isWalk      = Bool()
  val walkValid   = Vec(config.walkWidth, Bool())
  val walkInfo    = Vec(config.walkWidth, new AnsRobCommitInfo(params))
}

/** Each producer reports one accepted event. Main=0, StoreData=1 within a member. */
class AnsRobWriteback(val params: BundleParams = BundleParams()) extends Bundle {
  val robIdx        = UInt(params.robIndexWidth.W)
  val robUopIdx     = UInt(log2Ceil(params.renameWidth).W)
  val storeData     = Bool()
  val exceptionBits = UInt(params.exceptionBits.W)
  val trapValue     = UInt(params.xlen.W)
  val replayInst    = Bool()
  val flushPipe     = Bool()
  val flushTarget   = Valid(UInt(params.pcWidth.W))
  val writeFflags   = Bool()
  val fflags        = UInt(5.W)
  val mmio          = Bool()

  def eventMask: UInt = UIntToOH(Cat(robUopIdx, storeData), 2 * params.renameWidth)
}

class AnsRobLsqIO(val config: AnsRobParams) extends Bundle {
  val lcommit        = Output(UInt(config.commitCountWidth.W))
  val scommit        = Output(UInt(config.commitCountWidth.W))
  val commit         = Output(Bool())
  val pendingPtr     = Output(new AnsRobPtr(config))
  val pendingPtrNext = Output(new AnsRobPtr(config))
  val mmioBusy       = Input(Bool())
}

class AnsRobCsrIO(val params: BundleParams = BundleParams()) extends Bundle {
  val intrBitSet         = Input(Bool())
  val trapTarget         = Input(UInt(params.pcWidth.W))
  val wfiEvent           = Input(Bool())
  val criticalErrorState = Input(Bool())
  val fflags             = Output(Valid(UInt(5.W)))
  val dirtyFs            = Output(Bool())
  val retiredInstr       = Output(UInt(7.W))
}

class AnsRobExceptionInfo(val params: BundleParams = BundleParams()) extends Bundle {
  val robIdx        = UInt(params.robIndexWidth.W)
  val exceptionBits = UInt(params.exceptionBits.W)
  val trapValue     = UInt(params.xlen.W)
  val replayInst    = Bool()
  val flushPipe     = Bool()
}

/** Precise flush candidate; branch candidates use the same control payload. */
class AnsRobFlushInfo(val params: BundleParams = BundleParams()) extends Bundle {
  val robIdx      = UInt(params.robIndexWidth.W)
  val ftqPtr      = new FtqPtr(params)
  val ftqOffset   = UInt(params.ftqOffsetWidth.W)
  val target      = UInt(params.pcWidth.W)
  val flushItself = Bool()
  val replayInst  = Bool()
  val isInterrupt = Bool()
}

class AnsRobSnapshotPoint(val params: BundleParams, val config: AnsRobParams) extends Bundle {
  val slot   = UInt(2.W)
  val robIdx = UInt(params.robIndexWidth.W)
  val rabPtr = UInt(config.rabPtrWidth.W)
}

/** Rename announces creation before Dispatch records the corresponding RAB pointer. */
class AnsRobSnapshotCreate(val params: BundleParams) extends Bundle {
  val slot   = UInt(2.W)
  val robIdx = UInt(params.robIndexWidth.W)
}

class AnsRobDebugIO(val params: BundleParams, val config: AnsRobParams) extends Bundle {
  val occupancy    = UInt(config.occupancyWidth.W)
  val enqPtr       = new AnsRobPtr(config)
  val head         = new AnsRobEntry(params)
  val rabOccupancy = UInt(config.rabPtrWidth.W)
  val rabPending   = UInt(config.rabPtrWidth.W)
  val recovering   = Bool()
}

class AnsRobIO(val params: BundleParams, val config: AnsRobParams) extends Bundle {
  val enq             = new AnsRobEnqIO(params)
  val writeback       = Input(Vec(config.writebackPorts, Valid(new AnsRobWriteback(params))))
  val redirectIn      = Input(Valid(new AnsRenameRedirect(params)))
  val redirect        = Output(Valid(new AnsRenameRedirect(params)))
  val snapshotCapture = Output(Valid(new AnsRobSnapshotPoint(params, config)))
  val snapshotRestore = Input(Valid(new AnsRobSnapshotPoint(params, config)))
  val restore         = Output(Bool())
  val restoreDone     = Input(Bool())
  val walkApplied     = Input(Bool())
  val recovering      = Output(Bool())
  val rabCommits      = Output(new AnsRabCommitIO(params))
  val commits         = Output(new AnsRobCommitIO(params, config))
  val flushOut        = Output(Valid(new AnsRobFlushInfo(params)))
  val exception       = Output(Valid(new ExceptionInfo(params)))
  val lsq             = new AnsRobLsqIO(config)
  val csr             = new AnsRobCsrIO(params)
  val robDeqPtr       = Output(new AnsRobPtr(config))
  val robFull         = Output(Bool())
  val debug           = Output(new AnsRobDebugIO(params, config))
}
