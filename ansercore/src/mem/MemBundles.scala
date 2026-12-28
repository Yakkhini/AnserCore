// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem

import chisel3._
import chisel3.util.{Decoupled, Valid}

import anserl2.compactchi.CompactCHIRequesterIO

import ansercore.CoreConstant.XLEN
import ansercore.cache.dcache.{DCacheLoadIO, HasDCacheParameters}
import ansercore.cache.dcache.missqueue.MissIdNotify
import ansercore.mmu.l1tlb.{DTLBReq, DTLBResp, TLBAccessIO}

// Util Enum and Bundles for Memory Block

object LoadSize extends ChiselEnum {
  val byte, half, word, dword = Value
}

// Memory Block Inner Interface and Bundles

/** Load Unit I/O Bundle
  *
  * @groupname requests Request interfaces
  * @groupname memory Memory interfaces
  * @groupprio requests 0
  * @groupprio memory 1
  */
class LoadUnitIO extends MemBundle {

  /** Receives load requests from the issue queue.
    * @group requests
    */
  val issue = Flipped(Decoupled(new IssueToLoadIO))
  // TODO: val replay
  // TODO: val prefetch

  /** Translates virtual addresses for load accesses.
    * @group memory
    */
  val dtlb = new TLBAccessIO(new DTLBReq, new DTLBResp)

  /** Accesses the L1 data cache.
    * @group memory
    */
  val dcache = new DCacheLoadIO

  /** Sends load results to the write-back stage. */
  val wb = Decoupled(new LoadToWBIO)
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

  // TODO: Connect internally to LoadReplayQueue once implemented.
  /** Notifies which MSHR completed refill installation.
    * @group memory
    */
  val refillWakeup = Decoupled(new MissIdNotify)

  /** Notifies which MSHR completed without cache installation and requires replay.
    * @group memory
    */
  val loadReplay = Decoupled(new MissIdNotify)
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
