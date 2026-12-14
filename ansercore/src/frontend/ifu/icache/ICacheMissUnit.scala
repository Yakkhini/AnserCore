// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.icache

import chisel3._
import chisel3.util._
import utils.{LowPriorityOH, Mux1H}

class ICacheMissUnit extends ICacheModule {
  class ICacheMissUnitIO extends ICacheBundle {
    val flush       = Input(Bool())
    val alloc       = Flipped(Decoupled(new MSHRAllocReq))
    val lookupProbe = Flipped(new MSHRLookupProbeIO)
    val fetchProbe  = Flipped(new MSHRFetchProbeIO)
    val l2          = new ICacheL2IO
    val refill      = new ICacheRefillIO
  }
  val io = IO(new ICacheMissUnitIO)

  val mshrs      = RegInit(VecInit.fill(NumMshrs)(0.U.asTypeOf(new MshrEntry)))
  val buffer     = RegInit(0.U.asTypeOf(new MissDataBuffer))
  val refillFire = io.refill.req.fire

  // -----------------------allocate and probe-------------------------//
  val freeEntries = VecInit(mshrs.map(_.isIDLE)).asUInt
  val allocOH     = LowPriorityOH(freeEntries)
  io.alloc.ready := freeEntries.orR

  val lookupHits   = Wire(Vec(NumMshrs, Bool()))
  val reservedWays = Wire(Vec(NumMshrs, UInt(numWays.W)))
  val fetchHits    = Wire(Vec(NumMshrs, Bool()))
  for ((entry, idx) <- mshrs.zipWithIndex) {
    val pending      = entry.isPending
    val lookupSetHit = pending && entry.setIdx === io.lookupProbe.setIdx
    lookupHits(idx)   := lookupSetHit && entry.tag === io.lookupProbe.tag
    reservedWays(idx) := Mux(lookupSetHit, entry.refillWay, 0.U)
    val refillAvailable = entry.state === MSHRState.refill && buffer.idx === idx.U && io.refill.req.ready
    fetchHits(idx) := pending && !refillAvailable && entry.setIdx === io.fetchProbe.setIdx &&
      (entry.refillWay & io.fetchProbe.wayOH).orR
  }
  io.lookupProbe.pendingLineWayOH := Mux1H(lookupHits.toSeq, mshrs.map(_.refillWay))
  io.lookupProbe.reservedWayMask := reservedWays.reduce(_ | _)
  // The queue can forward a newly allocated way before its MSHR is registered.
  val allocatingProbedWay = io.alloc.fire && io.alloc.bits.setIdx === io.fetchProbe.setIdx &&
    (io.alloc.bits.wayOH & io.fetchProbe.wayOH).orR
  io.fetchProbe.refillPending := fetchHits.asUInt.orR || allocatingProbedWay

  // -----------------------memory request-----------------------------//
  val issueEntries = VecInit(mshrs.map(_.isIssue)).asUInt
  val issueIdx     = PriorityEncoder(issueEntries)
  val issueValid   = !io.flush && issueEntries.orR
  val issueEntry   = mshrs(issueIdx)

  io.l2.req.valid     := issueValid
  io.l2.req.bits.id   := issueIdx
  io.l2.req.bits.addr := issueEntry.firstBeatAddr

  // -----------------------memory response and refill-----------------//
  val resp        = io.l2.resp.bits
  val respIdx     = if (NumMshrs == 1) 0.U else resp.id(MshrIdxWidth - 1, 0)
  val discardResp = io.flush || mshrs(respIdx).state === MSHRState.discard
  // The memory port returns the beats of a line together, starting at beat zero.
  io.l2.resp.ready := discardResp || (!buffer.refill && (buffer.beats === 0.U || resp.id === buffer.idx))
  val lastBeatFire = io.l2.resp.fire && resp.last
  when(io.flush || refillFire) {
    buffer.refill := false.B
    buffer.beats  := 0.U
  }.elsewhen(io.l2.resp.fire && !discardResp) {
    buffer.idx                := respIdx
    buffer.data(buffer.beats) := resp.data
    buffer.beats              := buffer.beats + 1.U
    buffer.refill             := resp.last
    assert(resp.last === (buffer.beats === (ICacheToL2BeatsPerLine - 1).U))
  }

  val refillEntry = mshrs(buffer.idx)
  io.refill.req.valid                   := buffer.refill && !io.flush
  io.refill.req.bits.id                 := buffer.idx
  io.refill.req.bits.refillInfo.setIdx  := refillEntry.setIdx
  io.refill.req.bits.refillInfo.wayMask := refillEntry.refillWay
  io.refill.req.bits.pTag               := refillEntry.tag
  io.refill.req.bits.data               := buffer.data.asUInt

  // -----------------------entry state--------------------------------//
  for ((entry, idx) <- mshrs.zipWithIndex) {
    val receivedLast = lastBeatFire && resp.id === idx.U
    when(io.flush) {
      // An issued ID stays reserved until memory returns its last beat.
      val awaitingMemory = entry.state === MSHRState.response || entry.state === MSHRState.discard
      entry.state := Mux(awaitingMemory && !receivedLast, MSHRState.discard, MSHRState.idle)
    }.otherwise {
      switch(entry.state) {
        is(MSHRState.idle) {
          when(io.alloc.fire && allocOH(idx)) {
            entry.state     := MSHRState.issue
            entry.tag       := io.alloc.bits.tag
            entry.setIdx    := io.alloc.bits.setIdx
            entry.refillWay := io.alloc.bits.wayOH
          }
        }
        is(MSHRState.issue) {
          when(io.l2.req.fire && issueIdx === idx.U)(entry.state := MSHRState.response)
        }
        is(MSHRState.response) {
          when(receivedLast)(entry.state := MSHRState.refill)
        }
        is(MSHRState.refill) {
          when(refillFire && buffer.idx === idx.U)(entry.state := MSHRState.idle)
        }
        is(MSHRState.discard) {
          when(receivedLast)(entry.state := MSHRState.idle)
        }
      }
    }
  }
}
