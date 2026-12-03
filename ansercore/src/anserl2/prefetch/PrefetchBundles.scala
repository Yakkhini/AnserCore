/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.prefetch

import anserl2.{CacheParams, ProtocolWidths}
import chisel3._
import chisel3.util.Decoupled

object PrefetchSource {
  val None     = 0
  val VBOP     = 1
  val PBOP     = 2
  val L1D      = 3
  val External = L1D
}

/** MainPipe training snapshot with Compact CHI demand classification. Only cacheable demand misses or hits on
  * prefetched blocks enter learning.
  */
class PrefetchTrain(p: CacheParams) extends Bundle {
  val address        = UInt(p.addrBits.W)
  val vaddr          = UInt(ProtocolWidths.vaddr.W)
  val vaddrValid     = Bool()
  val unique         = Bool()
  val source         = UInt(ProtocolWidths.nodeId.W)
  val hit            = Bool()
  val prefetched     = Bool()
  val prefetchSource = UInt(2.W)
  val requestSource  = UInt(4.W)
  val demand         = Bool()
  val traceTag       = Bool()
}

class PrefetchRequest(p: CacheParams) extends Bundle {
  val address        = UInt(p.addrBits.W)
  val vaddr          = UInt(ProtocolWidths.vaddr.W)
  val unique         = Bool()
  val source         = UInt(ProtocolWidths.nodeId.W)
  val prefetchSource = UInt(2.W)
  val traceTag       = Bool()
}

/** One outstanding, ordered translation. The provider returns cacheable=true only after translation and permission
  * checks complete for this address.
  */
class PrefetchTranslation(p: CacheParams) extends Bundle {
  val req  = Decoupled(UInt(ProtocolWidths.vaddr.W))
  val resp = Flipped(Decoupled(new Bundle {
    val paddr     = UInt(p.addrBits.W)
    val cacheable = Bool()
  }))
}

/** Terminal feedback from the local Stash lifecycle. Learning uses delayed training addresses rather than response-hit
  * bonuses.
  */
class PrefetchResponse(p: CacheParams) extends Bundle {
  val address        = UInt(p.addrBits.W)
  val vaddr          = UInt(ProtocolWidths.vaddr.W)
  val prefetchSource = UInt(2.W)
  val denied         = Bool()
  val traceTag       = Bool()
}

/** ChiselDB training event in the teacher address space. */
class BOPTrainDbEntry(addrBits: Int) extends Bundle {
  val address    = UInt(addrBits.W)
  val offset     = SInt(12.W)
  val hit        = Bool()
  val prefetched = Bool()
  val phaseEnd   = Bool()
  val phaseScore = UInt(8.W)
}

class BOPIssueDbEntry(p: CacheParams) extends Bundle {
  val address   = UInt(p.addrBits.W)
  val source    = UInt(2.W)
  val uniqueReq = Bool()
  val traceTag  = Bool()
}

class BOPFeedbackDbEntry(p: CacheParams) extends Bundle {
  val address  = UInt(p.addrBits.W)
  val source   = UInt(2.W)
  val denied   = Bool()
  val traceTag = Bool()
}
