// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.wayLookupQueue

import chisel3._
import chisel3.util._

import utils.HasCircularQueuePtrHelper
import ansercore.frontend.FrontendExcept

class WayLookupQueue extends WayLookupQueueModule with HasCircularQueuePtrHelper {
  class WayLookupQueueIO extends WayLookupQueueBundle {
    val flush      = Input(Bool())
    val lookupPush = Flipped(Decoupled(new WayLookupPacket))
    val fetchPop   = Decoupled(new WayLookupPacket)
    val probe      = Flipped(new WayLookupProbeIO)
  }

  val io = IO(new WayLookupQueueIO)

  // -----------------------alias------------------------------//
  val flush         = io.flush
  val pushPacket    = io.lookupPush.bits
  val pushValid     = io.lookupPush.valid
  val fetchPopReady = io.fetchPop.ready
  val pushFire      = io.lookupPush.fire
  val popFire       = io.fetchPop.fire

  // -----------------------fifo-------------------------------//
  // Lookup enqueues and fetch dequeues independently. The enqueue pointer identifies the single pending exception.
  val entries     = Reg(Vec(WayLookupQueueDepth, new WayLookupEntry))
  val exceptEntry = RegInit(0.U.asTypeOf(new WayLookupExceptionEntry))
  val pushPtr     = RegInit(0.U.asTypeOf(new WayLookupPtr))
  val popPtr      = RegInit(0.U.asTypeOf(new WayLookupPtr))
  val full        = isFull(pushPtr, popPtr)
  val empty       = isEmpty(pushPtr, popPtr)
  val occupied    = circularRangMask(popPtr, pushPtr)

  val exceptValid = exceptEntry.valid
  // A pending exception stalls new lookups.
  val exceptStall = exceptValid
  val pushReady   = !(full || exceptStall)

  when(flush) {
    pushPtr := 0.U.asTypeOf(new WayLookupPtr)
  }.elsewhen(pushFire) {
    pushPtr := pushPtr + 1.U
  }

  when(flush) {
    popPtr := 0.U.asTypeOf(new WayLookupPtr)
  }.elsewhen(popFire) {
    popPtr := popPtr + 1.U
  }

  when(flush) {
    exceptEntry := 0.U.asTypeOf(new WayLookupExceptionEntry)
  }.elsewhen(pushFire) {
    exceptEntry.ptr    := pushPtr.value
    exceptEntry.except := pushPacket.exceptInfo
  }

  // Write the selected entry on enqueue.
  entries.zipWithIndex.foreach { case (entry, idx) =>
    val pushEn = pushFire && pushPtr.value === idx.U
    when(pushEn) {
      entry := pushPacket.wayLookupInfo
    }
  }
  // ---------------------pop----------------------------------//
  val popEntry  = entries(popPtr.value)
  val popValid  = !empty
  val popPacket = Wire(new WayLookupPacket)
  popPacket.wayLookupInfo := popEntry
  popPacket.exceptInfo    := Mux(exceptEntry.ptr === popPtr.value, exceptEntry.except, FrontendExcept.none)

  io.lookupPush.ready := pushReady
  io.fetchPop.valid   := popValid || pushValid
  io.fetchPop.bits    := Mux(empty, pushPacket, popPacket)

  // Check only entries that fetch has yet to consume. A zero way mask cannot conflict.
  def cachelineConflict(setIdx: UInt, wayMask: UInt): Bool = {
    entries.zipWithIndex
      .map { case (entry, idx) =>
        val valid     = occupied(idx)
        val cacheable = !entry.itlbInfo.isNC && !entry.itlbInfo.isMMIO
        val set       = entry.cacheInfo.vSetIdx
        val hit       = valid && cacheable && (set === setIdx) &&
          (entry.cacheInfo.wayMask & wayMask).orR
        hit
      }
      .reduce(_ || _)
  }

  io.probe.conflict := cachelineConflict(io.probe.setIdx, io.probe.wayOH)
}
