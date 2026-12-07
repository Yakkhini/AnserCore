/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import chisel3._
import chisel3.util._

object CacheState extends ChiselEnum {
  val I, SC, UC, UD = Value
}

object Alias {

  /** Compact CHI TagAlias_Width may be zero; every alias then matches. */
  def equal(a: UInt, b: UInt, p: CacheParams): Bool    =
    if (p.aliasBits == 0) true.B else a === b
  def mismatch(a: UInt, b: UInt, p: CacheParams): Bool =
    if (p.aliasBits == 0) false.B else a =/= b
}

/** Indexed current Directory storage, for observation only. */
class DirectoryEntryObservation(p: CacheParams) extends Bundle {
  val tag         = UInt(p.tagBits.W)
  val state       = UInt(2.W)
  val client      = Bool()
  val clientState = UInt(2.W)
  val clientID    = UInt(ProtocolWidths.nodeId.W)
}

class MetaEntry(p: CacheParams) extends Bundle {
  val state       = CacheState()
  val client      = Bool()
  val clientState = UInt(2.W)
  val clientID    = UInt(ProtocolWidths.nodeId.W)
  val alias       = UInt(p.aliasWidth.W)
  val prefetch    = Bool()
  val prefetchSrc = UInt(2.W)
  val accessed    = Bool()
  val tagErr      = Bool()
  val dataErr     = Bool()

}

/** Bit-identical metadata snapshot for task queues. A plain state encoding avoids legacy Chisel Enum annotations on Mem
  * ports; live state remains strongly typed in Directory/MSHRCtl.
  */
class MetaSnapshot(p: CacheParams) extends Bundle {
  val state       = UInt(2.W)
  val client      = Bool()
  val clientState = UInt(2.W)
  val clientID    = UInt(ProtocolWidths.nodeId.W)
  val alias       = UInt(p.aliasWidth.W)
  val prefetch    = Bool()
  val prefetchSrc = UInt(2.W)
  val accessed    = Bool()
  val tagErr      = Bool()
  val dataErr     = Bool()
}

class MSHRInfo(p: CacheParams) extends Bundle {
  val valid               = Bool()
  val set                 = UInt(p.setBits.W)
  val way                 = UInt(p.wayBits.W)
  val tag                 = UInt(p.tagBits.W) // original request tag
  val metaTag             = UInt(p.tagBits.W) // saved directory/victim tag
  val meta                = new MetaEntry(p)
  val dirHit              = Bool()
  val blockRefill         = Bool()
  val willFree            = Bool()
  val aliasTask           = Bool()
  val isPrefetch          = Bool()
  val coversSharedHint    = Bool()
  val coversUniqueHint    = Bool()
  val prefetchMerge       = Bool()
  val prefetchMergeClosed = Bool()
  val wCompFirst          = Bool()
  val wVictimResp         = Bool()
  val wReplResp           = Bool()
  val wSnoopAckLast       = Bool()
  val retryActive         = Bool()
  val sVictimReq          = Bool()
  val sCmoResp            = Bool()
  val sCmoMetaW           = Bool()
  val replaceData         = Bool()
  val victimToClean       = Bool()
}

class NestedWriteback(p: CacheParams) extends Bundle {
  val set           = UInt(p.setBits.W)
  val tag           = UInt(p.tagBits.W)
  val cSetDirty     = Bool()
  val cRetainClient = Bool() // Snoop data copy preserves the independently received client state.
  val bInvDirty     = Bool()
  val bToClean      = Bool()
  val bToShared     = Bool()
  val bToInvalid    = Bool()
  val denied        = Bool()
  val corrupt       = Bool()
}

class DirRead(p: CacheParams) extends Bundle {
  val tag            = UInt(p.tagBits.W)
  val set            = UInt(p.setBits.W)
  val wayMask        = UInt(p.ways.W)
  val refill         = Bool()
  val mshrId         = UInt(p.mshrBits.W)
  val cmoAll         = Bool()
  val cmoWay         = UInt(p.wayBits.W)
  val refillPrefetch = Bool()
  val channel        = UInt(2.W)
  val opcode         = UInt(4.W)

}

class DirResult(p: CacheParams) extends Bundle {
  val hit    = Bool()
  val way    = UInt(p.wayBits.W)
  val tag    = UInt(p.tagBits.W)
  val set    = UInt(p.setBits.W)
  val meta   = new MetaEntry(p)
  val error  = Bool()
  val refill = Bool()

}

class ReplacerResult(p: CacheParams) extends Bundle {
  val way    = UInt(p.wayBits.W)
  val tag    = UInt(p.tagBits.W)
  val set    = UInt(p.setBits.W)
  val meta   = new MetaEntry(p)
  val mshrId = UInt(p.mshrBits.W)
  val retry  = Bool()
  val error  = Bool()

}

class MetaWrite(p: CacheParams) extends Bundle {
  val set  = UInt(p.setBits.W)
  val way  = UInt(p.wayBits.W)
  val meta = new MetaEntry(p)

}

class TagWrite(p: CacheParams) extends Bundle {
  val set = UInt(p.setBits.W)
  val way = UInt(p.wayBits.W)
  val tag = UInt(p.tagBits.W)

}

class DSBlock(p: CacheParams) extends Bundle {
  val data = Vec(p.beatCount, UInt(p.dataBits.W))

}

class DSRequest(p: CacheParams) extends Bundle {
  val set = UInt(p.setBits.W)
  val way = UInt(p.wayBits.W)
  val wen = Bool()

}

class MSHRBufRead(p: CacheParams) extends Bundle {
  val id = UInt(p.mshrBits.W)

}

class MSHRBufWrite(p: CacheParams) extends Bundle {
  val id       = UInt(p.mshrBits.W)
  val data     = new DSBlock(p)
  val beatMask = UInt(p.beatCount.W)

}

class WBBRead(p: CacheParams) extends Bundle {
  val id = UInt(p.wbbBits.W)

}

/** Live upstream WriteBackFull context broadcast for Snoop blocking. */
class WBBInfo(p: CacheParams) extends Bundle {
  val valid = Bool()
  val set   = UInt(p.setBits.W)
  val tag   = UInt(p.tagBits.W)
}

class WBBWrite(p: CacheParams) extends Bundle {
  val id       = UInt(p.wbbBits.W)
  val data     = new DSBlock(p)
  val beatMask = UInt(p.beatCount.W)

}
