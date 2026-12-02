/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.prefetch

import anserl2.{CacheParams, ProtocolWidths}
import chisel3._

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

/** ChiselDB records for the local PBOP teacher path only. */
class BOPTrainDbEntry(p: CacheParams) extends Bundle {
  val address    = UInt(p.addrBits.W)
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
