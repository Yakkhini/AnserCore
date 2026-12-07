/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._

import chisel3._
import chisel3.util._

object InternalOpcode {
  val ReadOnce      = 0.U(4.W)
  val ReadShared    = 1.U(4.W)
  val ReadUnique    = 2.U(4.W)
  val MakeUnique    = 3.U(4.W)
  val CleanShared   = 4.U(4.W)
  val CleanInvalid  = 5.U(4.W)
  val MakeInvalid   = 6.U(4.W)
  val StashShared   = 8.U(4.W)
  val StashUnique   = 9.U(4.W)
  val Evict         = 10.U(4.W)
  val WriteBackFull = 11.U(4.W)
  val Snoop         = 12.U(4.W)

  def isCmo(opcode: UInt): Bool        = opcode === CleanShared ||
    opcode === CleanInvalid || opcode === MakeInvalid
  def isRead(opcode: UInt): Bool       = opcode === ReadOnce ||
    opcode === ReadShared || opcode === ReadUnique
  def needsCompAck(opcode: UInt): Bool = opcode === ReadShared ||
    opcode === ReadUnique || opcode === MakeUnique
  def isStash(opcode: UInt): Bool      = opcode === StashShared || opcode === StashUnique
}

object TaskChannel {
  val Req = 0.U(2.W)
  val Evt = 1.U(2.W)
  val Snp = 2.U(2.W)
}

object TxTarget {
  val CchiRsp = 0
  val CchiDat = 1
  val CchiSnp = 2
  val ChiReq  = 3
  val ChiRsp  = 4
  val ChiDat  = 5
  val Dct     = 6
  val width   = 7
}

object ProtocolWidths {
  val nodeId = 11
  val txnId  = 12
  val size   = 3
  val vaddr  = 64
  val resp   = 3
  val dbId   = 12
}

class TaskBundle(p: CacheParams) extends Bundle {
  val tag                    = UInt(p.tagBits.W)
  val set                    = UInt(p.setBits.W)
  val off                    = UInt(6.W)
  val channel                = UInt(2.W)
  val opcode                 = UInt(4.W)
  val size                   = UInt(ProtocolWidths.size.W)
  val srcID                  = UInt(ProtocolWidths.nodeId.W)
  val tgtID                  = UInt(ProtocolWidths.nodeId.W)
  val txnID                  = UInt(ProtocolWidths.txnId.W)
  val dbID                   = UInt(ProtocolWidths.dbId.W)
  val expCompData            = Bool()
  val expCompAck             = Bool()
  val expCompStash           = Bool()
  val alias                  = UInt(p.aliasWidth.W)
  val vaddr                  = UInt(ProtocolWidths.vaddr.W)
  val vaddrValid             = Bool()
  val fromL2pft              = Bool()
  val mshrTask               = Bool()
  val mshrId                 = UInt(p.mshrBits.W)
  val way                    = UInt(p.wayBits.W)
  val wayMask                = UInt(p.ways.W)
  val denied                 = Bool()
  val corrupt                = Bool()
  val cmoAll                 = Bool()
  val cmoWay                 = UInt(p.wayBits.W)
  val refill                 = Bool()
  val refillDirty            = Bool()
  val stashRefillUnique      = Bool()
  val readSharedRefillUnique = Bool()
  val refillPrefetch         = Bool()
  val drainWriteBack         = Bool()
  val copySnoopData          = Bool()
  val cmoMetaOnly            = Bool()
  val captureVictim          = Bool()
  val replaceData            = Bool()
  val useMetaSnapshot        = Bool()
  val meta                   = new MetaSnapshot(p)
  val dirHit                 = Bool()
  val snpHitVictim           = Bool()
  val snpHitVictimIdx        = UInt(p.mshrBits.W)
  val snpHitVictimMeta       = new MetaSnapshot(p)
  val snpHitVictimToClean    = Bool()
  val snpHitVictimWithData   = Bool()
  val victimComplete         = Bool()
  val sendVictimData         = Bool()
  val sendVictimReq          = Bool()
  val invalidateVictim       = Bool() // deallocate a failed replacement Victim before releasing its owner
  val memAttr                = UInt(4.W)
  val likelyShared           = Bool()
  val writeBackId            = UInt(p.wbbBits.W)
  // Valid data beats carried by an upstream/downstream DAT task. Zero means
  // the legacy full-line task; partial refill replay sets exactly one bit.
  val beatMask               = UInt(p.beatCount.W)
  val partialData            = Bool()
  val earlyRefill            = Bool()
  val refillUseReservedWay   = Bool()
  val replProbe              = Bool()
  val txTarget               = UInt(TxTarget.width.W)
  val chiOpcode              = UInt(8.W)
  // Original Compact requester metadata is independent of lower completion tags.
  val upstreamTraceTag       = Bool()
  val traceTag               = Bool()
  val allowRetry             = Bool()
  val pCrdType               = UInt(4.W)
  val fwdNID                 = UInt(ProtocolWidths.nodeId.W)
  val fwdTxnID               = UInt(ProtocolWidths.txnId.W)
  val homeNID                = UInt(ProtocolWidths.nodeId.W)
  val retToSrc               = Bool()
  val fwdState               = UInt(ProtocolWidths.resp.W)
  val resp                   = UInt(ProtocolWidths.resp.W)
  val pftResp                = Bool()
  val prefetchSource         = UInt(2.W)
  val prefetchAddress        = UInt(ProtocolWidths.vaddr.W)
  val prefetchTraceTag       = Bool()
  val prefetchMergedDemand   = Bool()
  val writeBackFull          = Bool()

  def toTXRSP: Bool = txTarget(TxTarget.ChiRsp)
  def toTXDAT: Bool = txTarget(TxTarget.ChiDat)
}

class TaskWithData(p: CacheParams) extends Bundle {
  val task = new TaskBundle(p)
  val data = new DSBlock(p)
}

class PipeEntranceStatus(p: CacheParams) extends Bundle {
  val valid   = Bool()
  val channel = UInt(2.W)
  val tag     = UInt(p.tagBits.W)
  val set     = UInt(p.setBits.W)
}

class PipeStatus(p: CacheParams) extends Bundle {
  val valid         = Bool()
  val channel       = UInt(2.W)
  val mshrTask      = Bool()
  val writeBackFull = Bool()
  val pftResp       = Bool()

}

class PipeStatusWithCCHI(p: CacheParams) extends Bundle {
  val valid         = Bool()
  val channel       = UInt(2.W)
  val mshrTask      = Bool()
  val txTarget      = UInt(TxTarget.width.W)
  val needsCompAck  = Bool()
  val writeBackFull = Bool()
  val pftResp       = Bool()
}

class AMergeTask(p: CacheParams) extends Bundle {
  val id   = UInt(p.mshrBits.W)
  val task = new TaskBundle(p)
}

class PrefetchReq(p: CacheParams) extends Bundle {
  val address  = UInt(ProtocolWidths.vaddr.W)
  val unique   = Bool()
  val source   = UInt(2.W)
  val traceTag = Bool()
}

class BlockInfo extends Bundle {
  val blockREQ  = Bool()
  val blockSNP  = Bool()
  val blockEVT  = Bool()
  val blockMSHR = Bool()
  val blockCmo  = Bool()
}

class UpstreamRespInfo(p: CacheParams) extends Bundle {
  val set = UInt(p.setBits.W)
  val tag = UInt(p.tagBits.W)
}

class CCHISnoopTask(c: CompactCHIParams) extends Bundle {
  val address    = UInt(c.addrBits.W)
  val tagAlias   = UInt(c.tagAliasBits.W)
  val chiOpcode  = UInt(c.snpOpcodeBits.W)
  val targetID   = UInt(c.upstreamNodeIdBits.W)
  val snoopTxnID = UInt(c.dbidBits.W)
  val traceTag   = Bool()
}

class MSHRRequest(p: CacheParams) extends Bundle {
  val task      = new TaskBundle(p)
  val dirResult = new DirResult(p)
}
