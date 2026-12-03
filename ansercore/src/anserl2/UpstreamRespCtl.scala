/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._

import chisel3._
import chisel3.util._

/** Allocates and retires Compact CHI response DBIDs independently of MSHRs. */
class UpstreamRespCtl(c: CompactCHIParams, p: CacheParams) extends Module {
  val io = IO(new Bundle {
    val rspIn     = Flipped(Decoupled(new TaskBundle(p)))
    val rspOut    = Decoupled(new TaskBundle(p))
    val datIn     = Flipped(Decoupled(new TaskWithData(p)))
    val datOut    = Decoupled(new TaskWithData(p))
    val compAck   = Input(Valid(new CCHICompAck(c)))
    val info      = Output(Vec(p.mshrCount, Valid(new UpstreamRespInfo(p))))
    val block     = Output(Bool())
    val held      = Output(Bool())
    val freeCount = Output(UInt(Widths.index(p.mshrCount + 1).W))
  })

  val validReg        = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val srcReg          = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U(c.upstreamNodeIdBits.W))))
  val txnReg          = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U(c.txnIdBits.W))))
  val setReg          = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U(p.setBits.W))))
  val tagReg          = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U(p.tagBits.W))))
  val partialDbidReg  = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U(p.mshrBits.W))))
  val partialValidReg = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))

  val retireValid = io.compAck.valid && io.compAck.bits.txnID < p.mshrCount.U
  val retireId    = io.compAck.bits.txnID(p.mshrBits - 1, 0)
  val freeMask    = VecInit(
    (0 until p.mshrCount).map(i =>
      !validReg(i) ||
        (retireValid && retireId === i.U)
    )
  ).asUInt
  val hasFree     = freeMask.orR
  val allocId     = PriorityEncoder(freeMask)

  def needsAck(opcode: UInt): Bool = opcode === InternalOpcode.ReadShared ||
    opcode === InternalOpcode.ReadUnique || opcode === InternalOpcode.MakeUnique

  val heldChoice = RegInit(false.B)
  io.held := heldChoice
  val heldRsp        = RegInit(false.B)
  val heldDbid       = RegInit(0.U(p.mshrBits.W))
  val chooseRsp      = Mux(heldChoice, heldRsp, io.rspIn.valid)
  val chooseDat      = Mux(heldChoice, !heldRsp, !chooseRsp && io.datIn.valid)
  val chooseNeedsAck =
    Mux(chooseRsp, needsAck(io.rspIn.bits.opcode), Mux(chooseDat, needsAck(io.datIn.bits.task.opcode), false.B))
  val datNeedsAck    = needsAck(io.datIn.bits.task.opcode)
  val datReusesDbid  = io.datIn.bits.task.mshrTask && !io.datIn.bits.task.partialData &&
    partialValidReg(io.datIn.bits.task.mshrId)
  val partialReuse   = chooseDat && datReusesDbid
  // The selected channel owns the allocation port. Data with an existing or
  // unnecessary DBID can use the independent data output while RSP is selected.
  val bypassDat      = chooseRsp && io.datIn.valid && (!datNeedsAck || datReusesDbid)
  val canAccept      = !chooseNeedsAck || hasFree || partialReuse
  io.block     := !hasFree && !partialReuse
  io.freeCount := PopCount(freeMask)
  val selectedDbid = Mux(partialReuse, partialDbidReg(io.datIn.bits.task.mshrId), Mux(heldChoice, heldDbid, allocId))
  val selectedFire = io.rspIn.fire || (chooseDat && io.datIn.fire)
  when((io.rspOut.valid && !io.rspOut.ready) || (chooseDat && io.datOut.valid && !io.datOut.ready)) {
    heldChoice := true.B
    heldRsp    := chooseRsp
    heldDbid   := selectedDbid
  }
  when(selectedFire) {
    heldChoice := false.B
  }

  io.rspIn.ready           := chooseRsp && canAccept && io.rspOut.ready
  io.datIn.ready           := ((chooseDat && canAccept) || bypassDat) && io.datOut.ready
  io.rspOut.valid          := chooseRsp && canAccept
  io.datOut.valid          := (chooseDat && canAccept) || bypassDat
  io.rspOut.bits           := io.rspIn.bits
  io.datOut.bits           := io.datIn.bits
  // WriteBackCtl owns the DBID for CopyBackWrData.
  io.rspOut.bits.dbID      := Mux(
    needsAck(io.rspIn.bits.opcode),
    selectedDbid,
    Mux(io.rspIn.bits.opcode === InternalOpcode.WriteBackFull, io.rspIn.bits.dbID, 0.U),
  )
  io.datOut.bits.task.dbID := Mux(
    datNeedsAck,
    Mux(datReusesDbid, partialDbidReg(io.datIn.bits.task.mshrId), selectedDbid),
    0.U,
  )

  val allocFire = selectedFire && chooseNeedsAck && !partialReuse
  val allocSrc  = Mux(chooseRsp, io.rspIn.bits.srcID, io.datIn.bits.task.srcID)
  val allocTxn  = Mux(chooseRsp, io.rspIn.bits.txnID, io.datIn.bits.task.txnID)
  when(retireValid) {
    validReg(retireId) := false.B
    for (i <- 0 until p.mshrCount) {
      when(partialValidReg(i) && partialDbidReg(i) === retireId) {
        partialValidReg(i) := false.B
      }
    }
  }
  when(allocFire) {
    validReg(selectedDbid) := true.B
    srcReg(selectedDbid)   := allocSrc
    txnReg(selectedDbid)   := allocTxn
    setReg(selectedDbid)   := Mux(chooseRsp, io.rspIn.bits.set, io.datIn.bits.task.set)
    tagReg(selectedDbid)   := Mux(chooseRsp, io.rspIn.bits.tag, io.datIn.bits.task.tag)
    when(chooseDat && io.datIn.bits.task.partialData) {
      partialDbidReg(io.datIn.bits.task.mshrId)  := selectedDbid
      partialValidReg(io.datIn.bits.task.mshrId) := true.B
    }
  }
  when(io.datIn.fire && datReusesDbid) {
    partialValidReg(io.datIn.bits.task.mshrId) := false.B
  }

  for (i <- 0 until p.mshrCount) {
    io.info(i).valid    := validReg(i)
    io.info(i).bits.set := setReg(i)
    io.info(i).bits.tag := tagReg(i)
  }

  when(io.compAck.valid) {
    assert(retireValid && validReg(retireId), "CompAck does not match a live response context")
    assert(srcReg(retireId) === io.compAck.bits.srcID, "CompAck source does not match response context")
    // CompAck terminates this context; record its marker without reviving an MSHR.
    when(retireValid && validReg(retireId) && io.compAck.bits.traceTag) {
      printf(
        p"CompactCHI CompAck src=${io.compAck.bits.srcID} txn=${txnReg(retireId)} dbid=${io.compAck.bits.txnID} TraceTag=1\n"
      )
    }
  }
}
