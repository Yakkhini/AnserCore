// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem

import chisel3._
import chisel3.util.{Decoupled, Valid}

import ansercore.CoreConstant.XLEN
import ansercore.mmu.l1tlb.{DTLBReq, DTLBResp, TLBAccessIO}
import ansercore.cache.dcache.DCacheLoadIO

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
