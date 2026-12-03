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
    val in             = Flipped(Decoupled(new TaskBundle(p)))
    val out            = Decoupled(new TaskBundle(p))
    val mshrInfo       = Input(Vec(p.mshrCount, Valid(new MSHRInfo(p))))
    val mainPipeBlock  = Input(Vec(2, Bool()))
    val taskFromArb_s2 = Input(Valid(new TaskBundle(p)))
    val s1Entrance     = Input(Valid(new PipeEntranceStatus(p)))
    val aMergeTask     = Output(Valid(new AMergeTask(p)))
    val empty          = Output(Bool())
    val occupancy      = Output(UInt(Widths.index(entries + 1).W))
    val held           = Output(Bool())
  })

  val entriesReg  = RegInit(VecInit(Seq.fill(entries)(0.U.asTypeOf(new ReqEntry(p)))))
  val chosenValid = RegInit(false.B)
  val chosenId    = RegInit(0.U(Widths.index(entries).W))
  val chosenTask  = RegInit(0.U.asTypeOf(new TaskBundle(p)))
  io.held := chosenValid

  val sameAddress         = Wire(Vec(p.mshrCount, Bool()))
  val mergeCandidates     = Wire(Vec(p.mshrCount, Bool()))
  val duplicateCandidates = Wire(Vec(p.mshrCount, Bool()))
  for (i <- 0 until p.mshrCount) {
    val info = io.mshrInfo(i)
    sameAddress(i)         := info.valid && !info.bits.willFree &&
      info.bits.set === io.in.bits.set && info.bits.tag === io.in.bits.tag
    mergeCandidates(i)     := sameAddress(i) && info.bits.isPrefetch &&
      !info.bits.retryActive && !info.bits.blockRefill && !info.bits.prefetchMerge &&
      (io.in.bits.opcode === InternalOpcode.ReadShared) &&
      !info.bits.wCompFirst
    duplicateCandidates(i) := sameAddress(i) && info.bits.isPrefetch && io.in.bits.fromL2pft && !io.in.bits.pftResp
  }

  val mergeHit           = mergeCandidates.asUInt.orR
  val duplicateHit       = duplicateCandidates.asUInt.orR
  val mergeId            = PriorityEncoder(mergeCandidates)
  val duplicateId        = PriorityEncoder(duplicateCandidates)
  val retryOwnerConflict = sameAddress
    .zip(io.mshrInfo)
    .map { case (same, info) =>
      same && info.bits.isPrefetch && info.bits.retryActive
    }
    .reduce(_ || _)
  val addressConflict    = sameAddress.asUInt.orR && !mergeHit && !duplicateHit

  val setOccupants  = PopCount(
    io.mshrInfo.map(info => info.valid && !info.bits.willFree && info.bits.set === io.in.bits.set)
  )
  val inS2SameSet   = io.taskFromArb_s2.valid &&
    io.taskFromArb_s2.bits.set === io.in.bits.set
  val noFreeWay     = setOccupants + inS2SameSet.asUInt >= p.ways.U
  val blockedByPipe = io.mainPipeBlock.asUInt.orR

  val full = entriesReg.map(_.valid).reduce(_ && _)
  io.empty     := !chosenValid && !entriesReg.map(_.valid).reduce(_ || _)
  io.occupancy := PopCount(entriesReg.map(_.valid)) // chosenTask is a copy of its occupied entry.
  val freeMask     = VecInit(entriesReg.map(entry => !entry.valid)).asUInt
  val hasFreeEntry = freeMask.orR
  val canFlow      = io.in.valid && !chosenValid && !full && !addressConflict && !mergeHit && !duplicateHit &&
    !blockedByPipe && !noFreeWay
  val doFlow       = canFlow && io.out.ready

  io.out.valid := chosenValid || canFlow
  io.out.bits  := Mux(chosenValid, chosenTask, io.in.bits)
  io.in.ready  := !retryOwnerConflict && (mergeHit || duplicateHit ||
    (!chosenValid && !full))

  val inFire             = io.in.valid && io.in.ready
  val enqueue            = inFire && !doFlow && !mergeHit && !duplicateHit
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
    val entrySetBlocked   = io.mainPipeBlock.asUInt.orR ||
      (io.taskFromArb_s2.valid && io.taskFromArb_s2.bits.set === entry.task.set)
    selectedEntryValid(i) := entry.valid && !entryMshrConflict && !entrySetBlocked
  }
  val selectedEntry      = PriorityEncoder(selectedEntryValid)
  val selectedEntryFire  = !chosenValid && selectedEntryValid.asUInt.orR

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

  when(selectedEntryFire && !(enqueue && canFlow)) {
    chosenValid := true.B
    chosenId    := selectedEntry
    chosenTask  := entriesReg(selectedEntry).task
  }

  when(chosenValid && io.out.fire) {
    chosenValid                := false.B
    entriesReg(chosenId).valid := false.B
  }

  io.aMergeTask.valid     := io.in.valid && mergeHit
  io.aMergeTask.bits.id   := mergeId
  io.aMergeTask.bits.task := io.in.bits
  assert(!(io.aMergeTask.valid && !io.in.ready), "merge must not be backpressured")
}
