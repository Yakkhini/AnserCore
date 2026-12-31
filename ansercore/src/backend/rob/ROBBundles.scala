// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.rob

import ansercore.backend.BackendParameters.ftqParameters

import ansercore.frontend.ftq.FTQPtr

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.{ROBGroupInfo, SnapshotPoint}
import ansercore.backend.exu.csr._
import ansercore.backend.dispatch.ROBEnqIO
import ansercore.backend.rename.{RABCommitIO, RenameRedirect}

/** Metadata is per compressed group; destination mappings live in the RAB. */
class ROBEntry(val params: BundleParams = BundleParams()) extends Bundle {
  val valid         = Bool()
  // Only the wrap generation is stored; the seven slot bits belong to the bank/row address.
  val allocFlag     = Bool()
  val ftqPtr        = new FTQPtr
  val ftqOffset     = UInt(params.ftqOffsetWidth.W)
  val commitType    = CommitType()
  val group         = new ROBGroupInfo(params.uop)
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
  val isWFI         = Bool()

  def numUops: UInt       = group.numUops
  def retireCount: UInt   = group.retireCount
  def allEnqueued: Bool   = enqueuedUops === group.numUops
  def isWritebacked: Bool = allEnqueued && pendingWB === 0.U
  def faultReady: Bool    = allEnqueued && (faultFinal || pendingWB === 0.U)
  val needFlush           = Bool()
  val lastIsRVC           = Bool()
}

/** Retirement-only metadata. Completion counters stay in the main array. */
class ROBCommitEntry(val params: BundleParams) extends Bundle {
  val valid                             = Bool()
  val allocFlag                         = Bool()
  val ftqPtr                            = new FTQPtr
  val ftqOffset                         = UInt(params.ftqOffsetWidth.W)
  val commitType                        = CommitType()
  val retireCount                       = UInt(params.uop.retireCountWidth.W)
  val realDestSize                      = UInt(params.uop.archDestCountWidth.W)
  val fpWen                             = Bool()
  val wflags                            = Bool()
  val fflags                            = UInt(5.W)
  val mmio                              = Bool()
  val flushPipe                         = Bool()
  val blockBackward                     = Bool()
  val isWFI                             = Bool()
  val needFlush                         = Bool()
  val lastIsRVC                         = Bool()
  val allEnqueued                       = Bool()
  val normalReady                       = Bool()
  val readyForFault                     = Bool()
  def fromStored(entry: ROBEntry): Unit = {
    elements.foreach { case (name, data) => entry.elements.get(name).foreach(data := _) }
    retireCount   := entry.retireCount
    allEnqueued   := entry.allEnqueued
    normalReady   := entry.isWritebacked
    readyForFault := entry.faultReady
  }
}

/** Full identity is reconstructed from the stored generation and the addressed physical slot. */
class ROBEntryView(params: BundleParams = BundleParams()) extends ROBEntry(params) {
  val robIdx                                       = UInt(params.robIndexWidth.W)
  def fromStored(entry: ROBEntry, ptr: UInt): Unit = {
    elements.foreach { case (name, data) =>
      if (name != "robIdx") data := entry.elements(name)
    }
    robIdx := ptr
  }
  def isMemory: Bool                               =
    commitType === CommitType.Load.U || commitType === CommitType.Store.U || commitType === CommitType.Atomic.U
}

class ROBCommitInfo(val params: BundleParams = BundleParams()) extends Bundle {
  val ftqPtr                                  = new FTQPtr
  val ftqOffset                               = UInt(params.ftqOffsetWidth.W)
  val realDestSize                            = UInt(params.uop.archDestCountWidth.W)
  val retireCount                             = UInt(params.uop.retireCountWidth.W)
  val commitType                              = CommitType()
  val fpWen                                   = Bool()
  val wflags                                  = Bool()
  val fflags                                  = UInt(5.W)
  def fromCommit(entry: ROBCommitEntry): Unit =
    elements.foreach { case (name, data) => data := entry.elements(name) }

}

class ROBWalkInfo(val params: BundleParams)                        extends Bundle {
  val realDestSize = UInt(params.uop.archDestCountWidth.W)
}
class ROBCommitIO(val params: BundleParams, val config: ROBParams) extends Bundle {
  val base        = UInt(params.robIndexWidth.W)
  val isCommit    = Bool()
  val commitValid = Vec(config.commitWidth, Bool())
  val info        = Vec(config.commitWidth, new ROBCommitInfo(params))
  val isWalk      = Bool()
  val walkValid   = Vec(config.walkWidth, Bool())
  val walkInfo    = Vec(config.walkWidth, new ROBWalkInfo(params))
}

/** Port capabilities are elaboration-time choices; only supported fields cross registers. */
final case class ROBWBShape(
  fault:      Boolean = true,
  finalFault: Boolean = true,
  replay:     Boolean = true,
  flush:      Boolean = true,
  flags:      Boolean = true,
  mmio:       Boolean = true,
)
object ROBWBShape   {
  val Integer                  = ROBWBShape(false, false, false, false, false, false)
  val Branch                   = Integer.copy(flush = true)
  val Floating                 = Integer.copy(flags = true)
  val Control                  = Integer.copy(fault = true, flush = true)
  val Load                     = Integer.copy(fault = true, replay = true, mmio = true)
  val Store                    = Load.copy(finalFault = true, flush = true)
  def backend: Seq[ROBWBShape] = ROBWBTopology.backend.sources.map(_.shape)
}
class ROBWriteback(val params: BundleParams = BundleParams(), val shape: ROBWBShape = ROBWBShape()) extends Bundle {
  val robIdx                           = UInt(params.robIndexWidth.W)
  val robUopIdx                        = UInt(params.uop.uopIndexWidth.W)
  val completionIdx                    = UInt(params.uop.completionIndexWidth.W)
  val faultFinalField                  = Option.when(shape.finalFault)(Bool())
  val exceptionField                   = Option.when(shape.fault)(UInt(params.exceptionBits.W))
  // Only fault-capable ports carry the architectural trap value.
  val value                            = Option.when(shape.fault)(UInt(params.xlen.W))
  val replayField                      = Option.when(shape.replay)(Bool())
  val flushField                       = Option.when(shape.flush)(Bool())
  val flagsField                       = Option.when(shape.flags)(Valid(UInt(5.W)))
  val mmioField                        = Option.when(shape.mmio)(Bool())
  def exceptionBits: UInt              = exceptionField.getOrElse(0.U(params.exceptionBits.W))
  def trapValue: UInt                  = value.getOrElse(0.U(params.xlen.W))
  def replayInst: Bool                 = replayField.getOrElse(false.B)
  def faultFinal: Bool                 = faultFinalField.getOrElse(exceptionBits.orR || replayInst)
  def flushPipe: Bool                  = flushField.getOrElse(false.B)
  def writeFflags: Bool                = flagsField.map(_.valid).getOrElse(false.B)
  def fflags: UInt                     = flagsField.map(_.bits).getOrElse(0.U(5.W))
  def mmio: Bool                       = mmioField.getOrElse(false.B)
  def fromFull(in: ROBWriteback): Unit = {
    robIdx        := in.robIdx
    robUopIdx     := in.robUopIdx
    completionIdx := in.completionIdx
    faultFinalField.foreach(_ := in.faultFinal)
    exceptionField.foreach(_ := in.exceptionBits)
    value.foreach(_ := in.trapValue)
    replayField.foreach(_ := in.replayInst)
    flushField.foreach(_ := in.flushPipe)
    flagsField.foreach { f =>
      f.valid := in.writeFflags
      f.bits  := in.fflags
    }
    mmioField.foreach(_ := in.mmio)
  }
}
object ROBWriteback {
  def ports(params: BundleParams, count: Int) = MixedVec(
    ROBWBTopology.generic(count).sources.map(s => new ROBWriteback(params, s.shape))
  )
}

class ROBLSQIO(val config: ROBParams) extends Bundle {
  val lcommit    = Output(UInt(config.commitCountWidth.W))
  val scommit    = Output(UInt(config.commitCountWidth.W))
  val deqCount   = Output(UInt(config.commitCountWidth.W))
  val pendingPtr = Output(new ROBPtr(config))
  val mmioBusy   = Input(Bool())
}

class ROBCSRIO(val params: BundleParams = BundleParams()) extends Bundle {
  val interrupt          = Input(Valid(new InterruptInfo))
  val trapRequest        = Decoupled(new TrapRequest(params))
  val trapResponse       = Flipped(Decoupled(new TrapResponse(params)))
  val wfiEvent           = Input(Bool())
  val criticalErrorState = Input(Bool())
  val fflags             = Output(Valid(UInt(5.W)))
  val dirtyFS            = Output(Bool())
  val retiredInstr       = Output(UInt(params.uop.retiredWidth(params.commitWidth).W))
}

class ROBExceptionInfo(val params: BundleParams = BundleParams()) extends Bundle {
  val robIdx           = UInt(params.robIndexWidth.W)
  val exceptionBits    = UInt(params.exceptionBits.W)
  val robUopIdx        = UInt(params.uop.uopIndexWidth.W)
  val completionIdx    = UInt(params.uop.completionIndexWidth.W)
  val faultFinal       = Bool()
  val trapValue        = UInt(params.xlen.W)
  val tvalIsPCRelative = Bool()
  val replayInst       = Bool()
  val flushPipe        = Bool()
}

class BranchRedirect(val params: BundleParams) extends Bundle {
  val robIdx            = UInt(params.robIndexWidth.W)
  val ftqPtr            = new FTQPtr
  val ftqOffset         = UInt(params.ftqOffsetWidth.W)
  val target            = UInt(params.pcWidth.W)
  val taken             = Bool()
  val targetAccessFault = Bool()
}

/** Precise flush candidate; branch candidates use the same control payload. */
class ROBFlushInfo(val params: BundleParams = BundleParams()) extends Bundle {
  val robIdx            = UInt(params.robIndexWidth.W)
  val ftqPtr            = new FTQPtr
  val ftqOffset         = UInt(params.ftqOffsetWidth.W)
  val ftqValid          = Bool()
  val target            = UInt(params.pcWidth.W)
  val flushItself       = Bool()
  val replayInst        = Bool()
  val isInterrupt       = Bool()
  val taken             = Bool()
  val targetAccessFault = Bool()
  val isBranch          = Bool()
  val fetchAction       = ansercore.BackendFetchAction()
}

class ROBDebugIO(val params: BundleParams, val config: ROBParams) extends Bundle {
  val occupancy    = UInt(config.occupancyWidth.W)
  val enqPtr       = new ROBPtr(config)
  val head         = new ROBEntryView(params)
  val rabOccupancy = UInt(config.rabPtrWidth.W)
  val rabPending   = UInt(config.rabPtrWidth.W)
  val recovering   = Bool()
}

class ROBIO(val params: BundleParams, val config: ROBParams) extends Bundle {
  val pcQuery                = Output(Valid(new ansercore.backend.datapath.RetirePCQuery(params)))
  val pcResponse             = Input(Valid(UInt(params.pcWidth.W)))
  val pcResponseIsSequential = Input(Bool())
  val pcResponseFault        = Input(UInt(6.W))
  val nonSpecBusy            = Input(Bool())
  val flushAccepted          = Input(Bool())
  val preciseBoundaryPending = Output(Bool())
  val nonSpecHead            = Output(Valid(UInt(params.robIndexWidth.W)))
  // An issued maintenance request cannot consume this cycle's admission bypass.
  val maintenanceHeadReady   = Output(Bool())
  val enq                    = new ROBEnqIO(params)
  val writeback              = Input(
    MixedVec(
      config.wbTopology.sources
        .map(_.shape)
        .map(s => Valid(new ROBWriteback(params, s)))
    )
  )
  val redirectIn             = Input(Valid(new RenameRedirect(params)))
  val snapshotCapture        = Output(Valid(new SnapshotPoint(params, config)))
  val snapshotRestore        = Input(Valid(new SnapshotPoint(params, config)))
  val restore                = Output(Bool())
  val restoreDone            = Input(Bool())
  val commitSafeNext         = Input(Bool())
  val replaySafeNext         = Input(Bool())
  val replayIdle             = Input(Bool())
  val recovering             = Output(Bool())
  val rabCommits             = Output(new RABCommitIO(params))
  val commits                = Output(new ROBCommitIO(params, config))
  val flushOut               = Output(Valid(new ROBFlushInfo(params)))
  val lsq                    = new ROBLSQIO(config)
  val csr                    = new ROBCSRIO(params)
  val robDeqPtr              = Output(new ROBPtr(config))
  val debug                  = Output(new ROBDebugIO(params, config))
}
