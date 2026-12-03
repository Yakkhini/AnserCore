/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import chisel3._
import chisel3.util._

class ReqEntry(p: CacheParams) extends Bundle {
  val valid = Bool()
  val task  = new TaskBundle(p)
}

/** Four-entry request buffer with a one-entry arbitration holding register. */
class RequestBuffer(p: CacheParams, entries: Int = 4) extends Module {
  require(entries > 0)

  val io = IO(new Bundle {
    val in                  = Flipped(Decoupled(new TaskBundle(p)))
    val out                 = Decoupled(new TaskBundle(p))
    val mshrInfo            = Input(Vec(p.mshrCount, Valid(new MSHRInfo(p))))
    val mainPipeBlock       = Input(Vec(2, Bool()))
    val taskFromArb_s2      = Input(Valid(new TaskBundle(p)))
    val pendingPrefetchLine = Input(Valid(UInt((p.tagBits + p.setBits).W)))
    val s1Entrance          = Input(Valid(new PipeEntranceStatus(p)))
    val aMergeTask          = Output(Valid(new AMergeTask(p)))
    val prefetchLookup      = Input(new PrefetchReq(p))
    val mayCancelHint       = Input(Bool())
    val canceledHint        = Output(Bool())
    val queuedPrefetchHit   = Output(Bool())
    val empty               = Output(Bool())
    val occupancy           = Output(UInt(Widths.index(entries + 1).W))
    val held                = Output(Bool())
  })

  val entriesReg  = RegInit(VecInit(Seq.fill(entries)(0.U.asTypeOf(new ReqEntry(p)))))
  val chosenValid = RegInit(false.B)
  val chosenId    = RegInit(0.U(Widths.index(entries).W))
  val chosenTask  = RegInit(0.U.asTypeOf(new TaskBundle(p)))
  val offered     = RegNext(io.out.valid && !io.out.ready, false.B)
  io.held := chosenValid

  val prefetchSet    = CacheAddress.set(io.prefetchLookup.address, p)
  val prefetchTag    = CacheAddress.tag(io.prefetchLookup.address, p)
  val prefetchOpcode = Mux(io.prefetchLookup.unique, InternalOpcode.StashUnique, InternalOpcode.StashShared)
  io.queuedPrefetchHit := entriesReg
    .map { entry =>
      val task         = entry.task
      val sameStash    = task.fromL2pft && task.opcode === prefetchOpcode
      val demandCovers =
        !task.fromL2pft && !task.denied && (task.opcode === InternalOpcode.ReadShared && !io.prefetchLookup.unique ||
          task.opcode === InternalOpcode.ReadUnique && task.expCompData)
      entry.valid && task.set === prefetchSet && task.tag === prefetchTag && (sameStash || demandCovers)
    }
    .reduce(_ || _)

  val sameAddress         = Wire(Vec(p.mshrCount, Bool()))
  val mergeCandidates     = Wire(Vec(p.mshrCount, Bool()))
  val duplicateCandidates = Wire(Vec(p.mshrCount, Bool()))
  for (i <- 0 until p.mshrCount) {
    val info = io.mshrInfo(i)
    sameAddress(i)         := info.valid && !info.bits.willFree &&
      info.bits.set === io.in.bits.set && info.bits.tag === io.in.bits.tag
    mergeCandidates(i)     := sameAddress(i) && info.bits.isPrefetch &&
      !info.bits.retryActive && !info.bits.blockRefill && !info.bits.prefetchMerge &&
      io.in.bits.opcode === InternalOpcode.ReadShared && !info.bits.prefetchMergeClosed
    duplicateCandidates(i) := sameAddress(i) && info.bits.isPrefetch && io.in.bits.fromL2pft && !io.in.bits.pftResp
  }

  val mergeHit           = mergeCandidates.asUInt.orR
  val duplicateHit       = duplicateCandidates.asUInt.orR
  val wantsUnique        = io.in.bits.opcode === InternalOpcode.StashUnique
  val ownerCoversHint    = sameAddress
    .zip(io.mshrInfo)
    .map { case (same, info) =>
      same && Mux(wantsUnique, info.bits.coversUniqueHint, info.bits.coversSharedHint)
    }
    .reduce(_ || _)
  val cancelHint         = io.mayCancelHint && io.in.bits.fromL2pft && (io.queuedPrefetchHit || ownerCoversHint)
  val mergeId            = PriorityEncoder(mergeCandidates)
  val duplicateId        = PriorityEncoder(duplicateCandidates)
  val retryOwnerConflict = sameAddress
    .zip(io.mshrInfo)
    .map { case (same, info) =>
      same && info.bits.isPrefetch && info.bits.retryActive
    }
    .reduce(_ || _)
  val addressConflict    = sameAddress.asUInt.orR && !mergeHit && !duplicateHit

  def noFreeWay(set: UInt): Bool              = {
    val occupants = PopCount(io.mshrInfo.map(info => info.valid && !info.bits.willFree && info.bits.set === set))
    val inS2      = io.taskFromArb_s2.valid && io.taskFromArb_s2.bits.set === set
    occupants +& inS2.asUInt >= p.ways.U
  }
  val blockedByPipe                           = io.mainPipeBlock.asUInt.orR
  def pendingPrefetch(task: TaskBundle): Bool = task.fromL2pft && io.pendingPrefetchLine.valid &&
    io.pendingPrefetchLine.bits === Cat(task.tag, task.set)
  val pipeTask                                = io.taskFromArb_s2.bits
  val prefetchBeforeOwner                     = pendingPrefetch(io.in.bits) || io.in.bits.fromL2pft &&
    io.taskFromArb_s2.valid && !pipeTask.mshrTask && pipeTask.fromL2pft && pipeTask.channel === TaskChannel.Req &&
    pipeTask.set === io.in.bits.set && pipeTask.tag === io.in.bits.tag

  val full = entriesReg.map(_.valid).reduce(_ && _)
  io.empty     := !chosenValid && !entriesReg.map(_.valid).reduce(_ || _)
  io.occupancy := PopCount(entriesReg.map(_.valid)) // chosenTask is a copy of its occupied entry.
  val freeMask = VecInit(entriesReg.map(entry => !entry.valid)).asUInt
  val canFlow  = io.in.valid && !chosenValid && !full && !addressConflict && !mergeHit && !duplicateHit && !cancelHint &&
    !blockedByPipe && !prefetchBeforeOwner && !noFreeWay(io.in.bits.set)
  val doFlow   = canFlow && io.out.ready

  io.in.ready := !retryOwnerConflict && (mergeHit || duplicateHit || cancelHint || !full)

  val inFire = io.in.valid && io.in.ready
  io.canceledHint := inFire && cancelHint
  val enqueue            = inFire && !doFlow && !mergeHit && !duplicateHit && !cancelHint
  val consumeChosen      = chosenValid && io.out.fire
  val entryReady         = Wire(Vec(entries, Bool()))
  val selectedEntryValid = Wire(Vec(entries, Bool()))
  for (i <- 0 until entries) {
    val entry             = entriesReg(i)
    val entryMshrConflict = io.mshrInfo
      .map(info =>
        info.valid && !info.bits.willFree && info.bits.set === entry.task.set &&
          (info.bits.tag === entry.task.tag || info.bits.wReplResp &&
            info.bits.meta.state =/= CacheState.I && info.bits.metaTag === entry.task.tag)
      )
      .reduce(_ || _)
    entryReady(i)         := entry.valid && !entryMshrConflict && !blockedByPipe && !pendingPrefetch(entry.task) &&
      !(io.taskFromArb_s2.valid && io.taskFromArb_s2.bits.set === entry.task.set) && !noFreeWay(entry.task.set)
    selectedEntryValid(i) := entryReady(i) &&
      !(io.s1Entrance.valid && io.s1Entrance.bits.set === entry.task.set) &&
      !(chosenValid && chosenTask.set === entry.task.set)
  }
  // Recheck only before the first offer. Same-cycle s1 depends on arbitration
  // at this output, so it gates the next selection, not the current valid.
  val chosenReady        = Mux1H(UIntToOH(chosenId, entries), entryReady)
  val cancelChosen       = chosenValid && !offered && !chosenReady
  io.out.valid := (chosenValid && !cancelChosen) || canFlow
  io.out.bits  := Mux(chosenValid, chosenTask, io.in.bits)
  val selectedEntry     = PriorityEncoder(selectedEntryValid)
  val selectedEntryFire = (!chosenValid || consumeChosen || cancelChosen) && selectedEntryValid.asUInt.orR

  when(enqueue) {
    val newEntry = Wire(new ReqEntry(p))
    newEntry                              := 0.U.asTypeOf(new ReqEntry(p))
    newEntry.valid                        := true.B
    newEntry.task                         := io.in.bits
    entriesReg(PriorityEncoder(freeMask)) := newEntry
    when(canFlow) {
      chosenValid := true.B
      chosenId    := PriorityEncoder(freeMask)
      chosenTask  := io.in.bits
    }
  }

  when(consumeChosen || cancelChosen) {
    chosenValid := false.B
  }
  when(consumeChosen) {
    entriesReg(chosenId).valid := false.B
  }

  // Refill the selection register on dequeue, without changing the held output.
  when(selectedEntryFire && !(enqueue && canFlow)) {
    chosenValid := true.B
    chosenId    := selectedEntry
    chosenTask  := entriesReg(selectedEntry).task
  }

  io.aMergeTask.valid     := io.in.valid && mergeHit
  io.aMergeTask.bits.id   := mergeId
  io.aMergeTask.bits.task := io.in.bits
  assert(!(io.aMergeTask.valid && !io.in.ready), "merge must not be backpressured")
}
