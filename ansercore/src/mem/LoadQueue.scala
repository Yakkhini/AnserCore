// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem

import chisel3._
import chisel3.util.{Mux1H, PriorityEncoderOH}

import ansercore.cache.dcache.HasDCacheParameters

/** Unified Load Queue
  *
  * Support store-load violation detection, load replay, and load MSHR wakeup.
  *
  * Currently, LoadQueue only supports load replay and MSHR wakeup. Store-load violation detection will be added later.
  *
  * ==Interface==
  *
  * See [[LoadQueueIO]].
  */
class LoadQueue extends MemModule with HasDCacheParameters {
  val io = IO(new LoadQueueIO)

  val entryCount = dcacheParams.nLQEntries
  val entries    = RegInit(VecInit(Seq.fill(entryCount)(0.U.asTypeOf(new LoadQueueEntry))))

  // Non-Blocking MSHR wakeup
  io.refillWakeup.ready := true.B
  io.loadReplay.ready   := true.B

  private def hasMSHRWakeup(mshrId: UInt): Bool = {
    val refillMatch = io.refillWakeup.fire && io.refillWakeup.bits.mshr_id === mshrId
    val replayMatch = io.loadReplay.fire && io.loadReplay.bits.mshr_id === mshrId

    refillMatch || replayMatch
  }

  // Replay Dequeue
  //
  /// Select up to LoadPipelineWidth distinct ready entries.
  /// TODO: Use a reusable arbiter module for this logic in the future
  val replayReadyMask = VecInit(entries.map(e => e.needReplay && !e.waitMshr)).asUInt

  val remainingReplayMask = Wire(Vec(LoadPipelineWidth, UInt(entryCount.W)))
  val replaySelectionOH   = Wire(Vec(LoadPipelineWidth, UInt(entryCount.W)))

  remainingReplayMask(0) := replayReadyMask

  for (port <- 0 until LoadPipelineWidth) {
    replaySelectionOH(port) := PriorityEncoderOH(remainingReplayMask(port))
    if (port + 1 < LoadPipelineWidth) {
      remainingReplayMask(port + 1) := remainingReplayMask(port) & ~replaySelectionOH(port)
    }
  }

  for (port <- 0 until LoadPipelineWidth) {
    io.replayDeq(port).valid := remainingReplayMask(port).orR
    io.replayDeq(port).bits  := Mux1H(replaySelectionOH(port), entries.map(_.req))
  }

  // Replay Enqueue
  //
  /// Guarantee that MSHR wakeup is not lost if the entry is enqueued in the same cycle
  val enqWaitMSHR = io.replayEnq.map(e => e.bits.waitMshr && !hasMSHRWakeup(e.bits.mshrId))

  // Entry Replay Info Update
  //
  /// TODO: Maybe there has some timing issue with when & elsewhen statements
  for (i <- 0 until entryCount) {
    val deqHits = (0 until LoadPipelineWidth)
      .map(port => io.replayDeq(port).fire && replaySelectionOH(port)(i))
    val deqHit  = deqHits.reduce(_ || _)

    val enqHits = (0 until LoadPipelineWidth)
      .map(port => io.replayEnq(port).valid && io.replayEnq(port).bits.req.lqIdx.value === i.U)
    val enqHit  = enqHits.reduce(_ || _)

    val enqBits   = Mux1H(enqHits, io.replayEnq.map(_.bits))
    val wakeupHit = entries(i).needReplay && entries(i).waitMshr && hasMSHRWakeup(entries(i).mshrId)

    when(enqHit) {
      entries(i).needReplay := true.B
      entries(i).waitMshr   := Mux1H(enqHits, enqWaitMSHR)
      entries(i).mshrId     := enqBits.mshrId
      entries(i).req        := enqBits.req
    }.elsewhen(deqHit) {
      entries(i).needReplay := false.B
      entries(i).waitMshr   := false.B
    }.elsewhen(wakeupHit) {
      entries(i).waitMshr := false.B
    }

  }
}
