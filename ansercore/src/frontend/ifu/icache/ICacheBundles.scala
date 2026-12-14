// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.icache

import chisel3._
import chisel3.util._
import utils.CircularQueuePtr
import ansercore.Parameters
import ansercore.frontend.FrontendExcept

class ICacheMemReq extends ICacheBundle {
  val id   = UInt((MshrIdxWidth + 1).W)
  val addr = UInt(ICacheToL2BeatAddrWidth.W)
}

class ICacheMemResp extends ICacheBundle {
  val id   = UInt((MshrIdxWidth + 1).W)
  val data = UInt(ICacheToL2DataWidth.W)
  val last = Bool()
}

class ICacheL2IO extends ICacheBundle {
  val req  = Decoupled(new ICacheMemReq)
  val resp = Flipped(Decoupled(new ICacheMemResp))
}

class ICacheRefillReq extends ICacheBundle {
  val id         = UInt((MshrIdxWidth + 1).W)
  val refillInfo = new ICacheRefillInfo
  val pTag       = UInt(TagWidth.W)
  val data       = UInt(CachelineBits.W)
}

class ICacheRefillInfo extends ICacheBundle {
  val setIdx  = UInt(SetIdxWidth.W)
  val wayMask = UInt(numWays.W)
}

class ICacheRefillIO extends ICacheBundle {
  // The request handshakes when ICache commits the tag and data writes in S1.
  val req = Decoupled(new ICacheRefillReq)
}

class ICacheTagEntry extends ICacheBundle {
  val valid = Bool()
  val tag   = UInt(TagWidth.W)
}

class ICacheDataEntry(bankBits: Int) extends ICacheBundle {
  val data = UInt(bankBits.W)
}

//MissUnit
class MshrEntry extends ICacheBundle {
  val state     = MSHRState()
  val refillWay = UInt(numWays.W)
  val setIdx    = UInt(SetIdxWidth.W)
  val tag       = UInt(TagWidth.W)

  def firstBeatAddr: UInt =
    Cat(tag, setIdx(PageSetIdxWidth - 1, 0), 0.U(ICacheToL2BeatWidth.W))

  def isIDLE: Bool    = state === MSHRState.idle
  def isPending: Bool = (state =/= MSHRState.idle) && (state =/= MSHRState.discard)
  def isIssue: Bool   = state === MSHRState.issue
}

object MSHRState extends ChiselEnum {
  val idle, issue, response, refill, discard = Value
}

class MissDataBuffer extends ICacheBundle {
  val refill = Bool()
  val beats  = UInt(ICacheToL2BeatWidth.W)
  val idx    = UInt(log2Ceil(NumMshrs).W)
  val data   = Vec(ICacheToL2BeatsPerLine, UInt(ICacheToL2DataWidth.W))
}

class MSHRLookupProbeIO extends ICacheBundle {
  val setIdx           = Output(UInt(SetIdxWidth.W))
  val tag              = Output(UInt(TagWidth.W))
  val pendingLineWayOH = Input(UInt(numWays.W))
  val reservedWayMask  = Input(UInt(numWays.W))
}

class MSHRFetchProbeIO extends ICacheBundle {
  val setIdx        = Output(UInt(SetIdxWidth.W))
  val wayOH         = Output(UInt(numWays.W))
  val refillPending = Input(Bool())
}

class MSHRAllocReq extends ICacheBundle {
  val setIdx = UInt(SetIdxWidth.W)
  val tag    = UInt(TagWidth.W)
  val wayOH  = UInt(numWays.W)
}

class ICacheTagArrayReadIO extends ICacheBundle {
  val req  = Decoupled(UInt(SetIdxWidth.W))
  // All ways of the requested set are returned one cycle after req.fire.
  val resp = Input(Vec(numWays, new ICacheTagEntry))
}

class ICacheTagWrite extends ICacheBundle {
  val setIdx = UInt(SetIdxWidth.W)
  val tags   = Vec(numWays, new ICacheTagEntry)
}

class ICacheLookupIO extends ICacheBundle {
  val s0TagRead = Decoupled(UInt(SetIdxWidth.W))

  val s1SetIdx = Output(UInt(SetIdxWidth.W))
  val s1Fire   = Output(Bool())

  val s2SetIdx     = Output(UInt(SetIdxWidth.W))
  val s2Tags       = Input(Vec(numWays, new ICacheTagEntry))
  // Replacement and hit updates both refer to s2SetIdx.
  val s2AllocWayOH = Input(UInt(numWays.W))
  // Pulse valid when S2 consumes a resident hit; bits select the hit way.
  val s2Hit        = Valid(UInt(numWays.W))

  val mshrProbe = new MSHRLookupProbeIO
  val mshrAlloc = Decoupled(new MSHRAllocReq)
}

class ICacheDataReadReq extends ICacheBundle {
  val setIdx         = UInt(SetIdxWidth.W)
  val halfwordOffset = UInt(log2Ceil(CachelineBytes / MinInstBytes).W)
  val readWayMask    = UInt(numWays.W)
}

class ICacheDataArrayReadIO extends ICacheBundle {
  val req  = Decoupled(new ICacheDataReadReq)
  // One cycle after req.fire, each enabled way returns slots starting at halfwordOffset.
  // Only slots within the requested cacheline are valid.
  val resp = Input(Vec(numWays, Vec(FetchBlockNumSlots, UInt((MinInstBytes * 8).W))))
}

class ICacheDataWrite extends ICacheBundle {
  val setIdx     = UInt(SetIdxWidth.W)
  val wayOH      = UInt(numWays.W)
  val data       = UInt(CachelineBits.W)
  val heldUpdate = UInt(numWays.W)
}

class ICacheFetchIO extends ICacheBundle {
  val req          = Decoupled(new ICacheDataReadReq)
  val s1Fire       = Output(Bool())
  // One-hot way selected by FetchPipe for the S2 instruction window.
  val s2Inst       = Input(Vec(FetchBlockNumSlots, UInt((MinInstBytes * 8).W)))
  val s2FetchWayOH = Output(UInt(numWays.W))
  val mshrProbe    = new MSHRFetchProbeIO

  // Keep FetchPipe's dataRead.field accesses on the flattened interface.
  def dataRead: this.type = this
}
