/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import chisel3._
import chisel3.util._

/** s0/s1/s2 entrance arbitration. The detailed resource blocking is supplied by MSHRCtl and MainPipe; this module only
  * applies the documented priority and keeps one MSHR replay task across a blocked directory cycle.
  */
class RequestArb(p: CacheParams) extends Module {
  val io = IO(new Bundle {
    val reqTask  = Flipped(Decoupled(new TaskBundle(p)))
    val evtTask  = Flipped(Decoupled(new TaskBundle(p)))
    val snpTask  = Flipped(Decoupled(new TaskBundle(p)))
    val mshrTask = Flipped(Decoupled(new TaskBundle(p)))

    val dirRead_s1          = Decoupled(new DirRead(p))
    val taskInfo_s1         = Valid(new TaskBundle(p))
    val taskToPipe_s2       = Valid(new TaskBundle(p))
    val refillBufRead_s2    = Valid(new MSHRBufRead(p))
    val writeBackBufRead_s2 = Valid(new WBBRead(p))
    val s1Entrance          = Valid(new PipeEntranceStatus(p))

    val fromMSHRCtl                 = Input(new BlockInfo)
    val fromMainPipe                = Input(new BlockInfo)
    val fromUpTXRSP                 = Input(Bool())
    val fromUpTXDAT                 = Input(Bool())
    val fromDownTXREQ               = Input(Bool())
    val fromDownTXRSP               = Input(Bool())
    val fromDownTXDAT               = Input(Bool())
    val fromDownDCT                 = Input(Bool())
    val replayTxBlock               = Input(UInt(TxTarget.width.W))
    val fromUpResp                  = Input(Bool())
    val fromPrefetchResp            = Input(Bool())
    val replayStatus                = Output(Valid(new TaskBundle(p)))
    val snapshotReplayDirectoryWait = Option.when(p.observeReplayStalls)(Output(Bool()))
    val pending_s2                  = Output(Valid(new TaskBundle(p)))
    val msInfo                      = Input(Vec(p.mshrCount, Valid(new MSHRInfo(p))))

    val status_s1     = Output(new PipeEntranceStatus(p))
    val statusVec     = Output(Vec(2, Valid(new PipeStatus(p))))
    val statusVecToTX = Output(Vec(2, Valid(new PipeStatusWithCCHI(p))))
    val wbfPending    = Output(Bool())
    val resetFinish   = Output(Bool())
  })

  val resetFinish = RegInit(false.B)
  val resetIdx    = RegInit((p.sets - 1).U(p.setBits.W))
  when(!resetFinish) {
    when(resetIdx === 0.U) {
      resetFinish := true.B
    }.otherwise {
      resetIdx := resetIdx - 1.U
    }
  }
  io.resetFinish := resetFinish

  val replayValid    = RegInit(false.B)
  val replayTask     = RegInit(0.U.asTypeOf(new TaskBundle(p)))
  val task_s2        = RegInit(0.U.asTypeOf(new TaskBundle(p)))
  val task_s2_valid  = RegInit(false.B)
  val taskPipe_q     = RegInit(0.U.asTypeOf(new TaskBundle(p)))
  val taskPipe_valid = RegInit(false.B)

  val dsMcp2Stall                                                = RegInit(false.B)
  val refillBypass                                               = replayValid && replayTask.useMetaSnapshot &&
    (replayTask.earlyRefill || replayTask.refillUseReservedWay)
  def txBlocked(task: TaskBundle, replay: Boolean = false): Bool = {
    val contexts     = io.fromUpResp && InternalOpcode.needsCompAck(task.opcode) &&
      (task.txTarget(TxTarget.CchiRsp) || task.txTarget(TxTarget.CchiDat))
    val destinations =
      if (replay) (task.txTarget & io.replayTxBlock).orR
      else
        (task.txTarget(TxTarget.CchiRsp) && io.fromUpTXRSP) ||
        (task.txTarget(TxTarget.CchiDat) && io.fromUpTXDAT) ||
        (task.txTarget(TxTarget.ChiReq) && io.fromDownTXREQ) ||
        (task.txTarget(TxTarget.ChiRsp) && io.fromDownTXRSP) ||
        (task.txTarget(TxTarget.ChiDat) && io.fromDownTXDAT) ||
        (task.txTarget(TxTarget.Dct) && io.fromDownDCT)
    contexts || destinations || (task.pftResp && io.fromPrefetchResp)
  }
  val mshrFire                                                   = io.mshrTask.valid && io.mshrTask.ready
  val replaySelected                                             = replayValid
  def pendingSet(task: TaskBundle): Bool                         =
    task_s2_valid && task_s2.set === task.set || taskPipe_valid && taskPipe_q.set === task.set
  val evtSelected                                                =
    !replaySelected && io.evtTask.valid && !pendingSet(io.evtTask.bits) && !txBlocked(io.evtTask.bits) &&
      !(io.evtTask.bits.writeBackFull && io.fromMSHRCtl.blockEVT) && !io.fromMainPipe.blockEVT
  val snpOwnerConflict                                           = !io.snpTask.bits.snpHitVictim && io.msInfo
    .map(s =>
      s.valid && !s.bits.willFree && s.bits.set === io.snpTask.bits.set &&
        (s.bits.tag === io.snpTask.bits.tag && s.bits.wCompFirst ||
          s.bits.wReplResp && s.bits.meta.state =/= CacheState.I && s.bits.metaTag === io.snpTask.bits.tag)
    )
    .reduce(_ || _)
  val snpSelected                                                = !replaySelected && !evtSelected && io.snpTask.valid && !pendingSet(io.snpTask.bits) &&
    !snpOwnerConflict && !txBlocked(io.snpTask.bits) &&
    !(io.fromMSHRCtl.blockSNP && !io.snpTask.bits.snpHitVictim) && !io.fromMainPipe.blockSNP
  val reqConflict                                                = io.msInfo
    .map(s =>
      s.valid && !s.bits.willFree &&
        s.bits.set === io.reqTask.bits.set &&
        (io.reqTask.bits.cmoAll || s.bits.tag === io.reqTask.bits.tag ||
          s.bits.wReplResp && s.bits.meta.state =/= CacheState.I && s.bits.metaTag === io.reqTask.bits.tag)
    )
    .reduce(_ || _) ||
    task_s2_valid && task_s2.set === io.reqTask.bits.set ||
    taskPipe_valid && taskPipe_q.set === io.reqTask.bits.set
  val reqSelected                                                = !replaySelected && !evtSelected && !snpSelected &&
    io.reqTask.valid && !reqConflict && !txBlocked(io.reqTask.bits) &&
    !(io.reqTask.bits.cmoAll && io.fromMainPipe.blockCmo) &&
    !io.fromMSHRCtl.blockREQ && !io.fromMainPipe.blockREQ
  val selectedValid                                              = replaySelected || evtSelected || snpSelected || reqSelected
  val selectedTask                                               = Wire(new TaskBundle(p))
  selectedTask := Mux(
    replaySelected,
    replayTask,
    Mux(evtSelected, io.evtTask.bits, Mux(snpSelected, io.snpTask.bits, io.reqTask.bits)),
  )
  when(snpSelected && io.snpTask.bits.snpHitVictim) {
    val owner = io.msInfo(io.snpTask.bits.snpHitVictimIdx)
    // Ingress holds the owner identity; accept the current ownership snapshot
    // only at this pipeline boundary. Earlier nested operations may update it.
    selectedTask.snpHitVictimMeta     := owner.bits.meta.asUInt.asTypeOf(new MetaSnapshot(p))
    selectedTask.snpHitVictimWithData := owner.bits.replaceData
    selectedTask.snpHitVictimToClean  := owner.bits.victimToClean
    selectedTask.way                  := owner.bits.way
    assert(owner.valid, "nested Snoop lost its reserved MSHR owner")
  }
  val initialStash = !replaySelected && !evtSelected && !snpSelected && !io.reqTask.bits.mshrTask &&
    io.reqTask.bits.channel === TaskChannel.Req && InternalOpcode.isStash(io.reqTask.bits.opcode)
  val baseReady     = resetFinish && (io.dirRead_s1.ready || refillBypass) && (!dsMcp2Stall || initialStash)
  val entranceReady = baseReady && (replaySelected || !txBlocked(selectedTask))
  val selectedFire  = entranceReady && selectedValid && !mshrFire
  io.snapshotReplayDirectoryWait.foreach(
    _ := resetFinish && replaySelected && replayTask.useMetaSnapshot &&
      !dsMcp2Stall && !mshrFire && !refillBypass && !io.dirRead_s1.ready
  )
  val lightPrefetch = !selectedTask.mshrTask && selectedTask.channel === TaskChannel.Req &&
    (selectedTask.fromL2pft || InternalOpcode.isStash(selectedTask.opcode))
  dsMcp2Stall := selectedFire && !lightPrefetch

  io.mshrTask.ready := resetFinish && !replayValid && !txBlocked(io.mshrTask.bits, replay = true) &&
    !io.fromMSHRCtl.blockMSHR && !io.fromMainPipe.blockMSHR
  io.evtTask.ready  := selectedFire && !mshrFire && evtSelected
  io.snpTask.ready  := selectedFire && !mshrFire && snpSelected
  io.reqTask.ready  := selectedFire && !mshrFire && reqSelected

  io.dirRead_s1.valid               := selectedFire && !refillBypass
  io.dirRead_s1.bits.tag            := selectedTask.tag
  io.dirRead_s1.bits.set            := selectedTask.set
  io.dirRead_s1.bits.wayMask        := Mux(selectedTask.wayMask.orR, selectedTask.wayMask, Fill(p.ways, 1.U(1.W)))
  io.dirRead_s1.bits.refill         := selectedTask.refill
  io.dirRead_s1.bits.mshrId         := selectedTask.mshrId
  io.dirRead_s1.bits.cmoAll         := selectedTask.cmoAll
  io.dirRead_s1.bits.cmoWay         := selectedTask.cmoWay
  io.dirRead_s1.bits.refillPrefetch := selectedTask.refill && selectedTask.fromL2pft
  io.dirRead_s1.bits.channel        := selectedTask.channel
  io.dirRead_s1.bits.opcode         := selectedTask.opcode

  when(mshrFire) {
    replayValid := true.B
    replayTask  := io.mshrTask.bits
  }.elsewhen(selectedFire && replaySelected) {
    replayValid := false.B
  }

  task_s2_valid  := selectedFire
  taskPipe_valid := task_s2_valid
  when(task_s2_valid) {
    taskPipe_q := task_s2
  }
  when(selectedFire) {
    task_s2 := selectedTask
  }

  io.pending_s2.valid    := task_s2_valid
  io.pending_s2.bits     := task_s2
  io.taskInfo_s1.valid   := selectedFire
  io.taskInfo_s1.bits    := selectedTask
  io.taskToPipe_s2.valid := taskPipe_valid
  io.taskToPipe_s2.bits  := taskPipe_q

  io.refillBufRead_s2.valid      := task_s2_valid && task_s2.mshrTask && task_s2.refill &&
    !task_s2.drainWriteBack && task_s2.opcode =/= InternalOpcode.MakeUnique
  io.refillBufRead_s2.bits.id    := task_s2.mshrId
  io.writeBackBufRead_s2.valid   := task_s2_valid &&
    (task_s2.mshrTask && (task_s2.drainWriteBack || task_s2.replaceData) ||
      task_s2.snpHitVictim && task_s2.snpHitVictimWithData)
  io.writeBackBufRead_s2.bits.id := Mux(
    task_s2.snpHitVictim,
    task_s2.snpHitVictimIdx,
    Mux(task_s2.drainWriteBack || task_s2.replaceData && !task_s2.sendVictimData, task_s2.writeBackId, task_s2.mshrId),
  )

  io.s1Entrance.valid        := selectedFire &&
    (selectedTask.channel =/= TaskChannel.Req || selectedTask.mshrTask && selectedTask.refill)
  io.s1Entrance.bits.valid   := io.s1Entrance.valid
  io.s1Entrance.bits.channel := selectedTask.channel
  io.s1Entrance.bits.tag     := selectedTask.tag
  io.s1Entrance.bits.set     := selectedTask.set

  io.status_s1.valid   := selectedFire
  io.status_s1.channel := selectedTask.channel
  io.status_s1.tag     := selectedTask.tag
  io.status_s1.set     := selectedTask.set

  io.statusVec(0).valid              := selectedFire
  io.statusVec(0).bits.valid         := selectedFire
  io.statusVec(0).bits.channel       := selectedTask.channel
  io.statusVec(0).bits.mshrTask      := selectedTask.mshrTask
  io.statusVec(0).bits.writeBackFull := selectedTask.writeBackFull
  io.statusVec(0).bits.pftResp       := selectedTask.pftResp
  io.statusVec(1).valid              := task_s2_valid
  io.statusVec(1).bits.valid         := task_s2_valid
  io.statusVec(1).bits.channel       := task_s2.channel
  io.statusVec(1).bits.mshrTask      := task_s2.mshrTask
  io.statusVec(1).bits.writeBackFull := task_s2.writeBackFull
  io.statusVec(1).bits.pftResp       := task_s2.pftResp

  for (i <- 0 until 2) {
    io.statusVecToTX(i).valid              := io.statusVec(i).valid
    io.statusVecToTX(i).bits.valid         := io.statusVec(i).valid
    io.statusVecToTX(i).bits.channel       := io.statusVec(i).bits.channel
    io.statusVecToTX(i).bits.mshrTask      := io.statusVec(i).bits.mshrTask
    io.statusVecToTX(i).bits.txTarget      := (if (i == 0) selectedTask.txTarget else task_s2.txTarget)
    io.statusVecToTX(i).bits.needsCompAck  := InternalOpcode.needsCompAck(
      if (i == 0) selectedTask.opcode else task_s2.opcode
    )
    io.statusVecToTX(i).bits.writeBackFull := io.statusVec(i).bits.writeBackFull
    io.statusVecToTX(i).bits.pftResp       := io.statusVec(i).bits.pftResp
  }
  io.replayStatus.valid := replayValid
  io.replayStatus.bits  := replayTask
  io.wbfPending         := io.evtTask.valid && io.evtTask.bits.opcode === InternalOpcode.WriteBackFull
}
