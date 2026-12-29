// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem

import chisel3._
import chisel3.util.{Decoupled, Valid}

import anserl2.compactchi.CompactCHIRequesterIO

import ansercore.CoreConstant.XLEN
import ansercore.cache.dcache.{DCacheLoadIO, HasDCacheParameters, LQPtr}
import ansercore.cache.dcache.missqueue.MissIdNotify
import ansercore.mmu.l1tlb.{DTLBReq, DTLBResp, TLBAccessIO}

// Util Enum and Bundles for Memory Block

object LoadSize extends ChiselEnum {
  val byte, half, word, dword = Value
}

// Memory Block Inner Interface and Bundles

class LoadReplayDeqIO extends MemBundle {
  val pc            = UInt(PCWidth.W)
  val vaddr         = UInt(vaddrWidth.W)
  val signed        = Bool()
  val size          = LoadSize()
  val lqIdx         = new LQPtr
  val robIdx        = UInt(100.W)
  val prdIdx        = UInt(100.W)
  val rfWriteEnable = Bool()
}

class LoadReplayEnqIO extends MemBundle with HasDCacheParameters {
  val req      = new LoadReplayDeqIO
  val waitMshr = Bool()
  val mshrId   = UInt(MissIdBits.W)
}

/** Internal entry stored in [[LoadQueue]]. */
class LoadQueueEntry extends MemBundle with HasDCacheParameters {
  // Replay state
  //
  /// Cleared on replayDeq.fire without releasing the LoadQueue entry.
  val needReplay = Bool()
  val waitMshr   = Bool()
  val mshrId     = UInt(MissIdBits.W)
  val req        = new LoadReplayDeqIO

  // TODO: Add allocated, executed, paddr, isMMIO, and except as dispatch/commit/RAW/RAR/MMIO are integrated.
}

/** [[LoadQueue]] I/O bundle
  *
  * TODO: Maybe replay send and hadle will not be a enqueue and dequeue operation but a mark and trigger operation in
  * the future, so the interface may be changed to a mark and trigger or alike interface.
  *
  * @groupname replay Load replay interfaces
  * @groupname wakeup DCache MSHR wakeup interfaces
  * @groupprio replay 0
  * @groupprio wakeup 1
  */
class LoadQueueIO extends MemBundle with HasDCacheParameters {

  /** Enqueue entry sent from [[LoadUnitS2]] to [[LoadQueue]] for replay later.
    * @group replay
    */
  val replayEnq = Vec(LoadPipelineWidth, Flipped(Valid(new LoadReplayEnqIO)))

  /** Dequeue entry sent from [[LoadQueue]] to [[LoadUnitS0]] as a replay request.
    * @group replay
    */
  val replayDeq = Vec(LoadPipelineWidth, Decoupled(new LoadReplayDeqIO))

  /** Wakes entries sleeping on an MSHR whose refill completed and installed in DCache.
    * @group wakeup
    */
  val refillWakeup = Flipped(Decoupled(new MissIdNotify))

  /** Wakes entries sleeping on an MSHR whose refill completed without cache installation.
    *
    * For example, if an active MSHR is invalidated by an incoming `SnpMakeInvalid` or encounters a refill error, the
    * line is discarded instead of installed; waiting loads must replay and re-issue a new miss.
    *
    * @group wakeup
    */
  val loadReplay = Flipped(Decoupled(new MissIdNotify))

  // TODO: Add dispatch, commit, redirect, store RAW check, and DCache release RAR check interfaces.
}

/** Load Unit I/O Bundle
  *
  * @groupname requests Request interfaces
  * @groupname memory Memory interfaces
  * @groupname writeback Write-back and replay enqueue interfaces
  * @groupprio requests 0
  * @groupprio memory 1
  * @groupprio writeback 2
  */
class LoadUnitIO extends MemBundle {

  /** Receives load requests from the issue queue.
    * @group requests
    */
  val issue = Flipped(Decoupled(new IssueToLoadIO))

  /** Receives replay requests dequeued from [[LoadQueue]] (higher priority than issue).
    * @group requests
    */
  val replayDeq = Flipped(Decoupled(new LoadReplayDeqIO))
  // TODO: val prefetch

  /** Translates virtual addresses for load accesses.
    * @group memory
    */
  val dtlb = new TLBAccessIO(new DTLBReq, new DTLBResp)

  /** Accesses the L1 data cache.
    * @group memory
    */
  val dcache = new DCacheLoadIO

  /** Sends load results to the write-back stage.
    * @group writeback
    */
  val wb = Decoupled(new LoadToWBIO)

  /** Enqueues loads requiring replay into [[LoadQueue]].
    * @group writeback
    */
  val replayEnq = Valid(new LoadReplayEnqIO)
}

// Public Interface and Bundles

/** Top-level I/O bundle for [[MemBlock]].
  *
  * @groupname load Load pipeline interfaces
  * @groupname memory Memory subsystem interfaces
  * @groupprio load 0
  * @groupprio memory 1
  */
class MemBlockIO extends MemBundle with HasDCacheParameters {

  /** Load issue inputs from the backend, one per load pipeline.
    * @group load
    */
  val loadIssue = Vec(LoadPipelineWidth, Flipped(Decoupled(new IssueToLoadIO)))

  /** Load write-back outputs to the backend, one per load pipeline.
    * @group load
    */
  val loadWB = Vec(LoadPipelineWidth, Decoupled(new LoadToWBIO))

  /** Data TLB access ports, one per load pipeline.
    * @group memory
    */
  val dtlb = Vec(LoadPipelineWidth, new TLBAccessIO(new DTLBReq, new DTLBResp))

  /** Downstream L2 Compact-CHI requester interface from the L1 DCache.
    * @group memory
    */
  val l2 = new CompactCHIRequesterIO(chi, chiWayBits)
}

/** Main Pipeline I/O bundle from issue stage to load function unit stage */
class IssueToLoadIO extends MemBundle {
  // TODO 1: Move this to CoreBundles.scala in the future.
  // TODO 2: Decide width of robIdx and prdIdx, currently set to 100 bits for testing.
  // TODO 3: Considering a single IssueToFUIO like ExuInput in XiangShan?
  val pc = UInt(PCWidth.W)

  // Address Generation
  val src = UInt(XLEN.W)
  val imm = SInt(12.W)

  // Load Control
  val signed = Bool()
  val size   = LoadSize()
  val lqIdx  = new LQPtr

  // Write Back Metadata
  val robIdx        = UInt(100.W)
  val prdIdx        = UInt(100.W)
  val rfWriteEnable = Bool()
}

/** Main Pipeline I/O bundle from load function unit stage to write back stage */
class LoadToWBIO extends MemBundle {
  // TODO: Move this to CoreBundles.scala in the future.
  val data = UInt(XLEN.W)

  // Write Back Metadata
  val robIdx        = UInt(100.W)
  val prdIdx        = UInt(100.W)
  val rfWriteEnable = Bool()
}
