/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._

import chisel3._
import chisel3.util._

class SnoopAllocation(p: CacheParams) extends Bundle {
  val owner  = UInt(p.mshrBits.W)
  val dataId = UInt(p.wbbBits.W)
}

/** One reservation allocator for WBF and reverse-Snoop receive data. */
class WriteBackCtl(c: CompactCHIParams, p: CacheParams) extends Module {
  require(p.wbbReserved > 0, "WriteBackCtl needs at least one reserved writeback entry")
  require((BigInt(1) << c.dbidBits) >= p.wbbEntries)
  val io = IO(new Bundle {
    val alloc           = Input(Valid(new TaskBundle(p)))
    val allocId         = Output(UInt(p.wbbBits.W))
    val inflightWbf     = Input(UInt(2.W))
    val wbfPending      = Input(Bool())
    val snoopIn         = Flipped(Decoupled(new CCHISnoopTask(c)))
    val snoopOut        = Decoupled(new CCHISnoopTask(c))
    val snoopAlloc      = Output(Valid(new SnoopAllocation(p)))
    val snoopResp       = Input(Valid(new CCHISnoopResp(c)))
    val snoopRespToMSHR = Output(Valid(new CCHISnoopResp(c)))
    val snoopDataToMSHR = Output(Valid(new CCHIDataResp(c)))
    val snoopDataDone   = Input(Valid(UInt(p.wbbBits.W)))
    val dataResp        = Input(Valid(new CCHIDataResp(c)))
    val writeBack       = Output(Valid(new WBBWrite(p)))
    val drainTask       = Decoupled(new TaskBundle(p))
    val drainDone       = Input(Valid(UInt(p.wbbBits.W)))
    val info            = Output(Vec(p.wbbReserved, Valid(new WBBInfo(p))))
    val freeCount       = Output(UInt(Widths.index(p.wbbReserved + 1).W))
    val occupancy       = Output(UInt(Widths.index(p.wbbReserved + 1).W))
    val queued          = Output(UInt(3.W))
  })

  val slotBits                 = Widths.index(p.wbbReserved)
  val validReg                 = RegInit(VecInit(Seq.fill(p.wbbReserved)(false.B)))
  val snoopReg                 = RegInit(VecInit(Seq.fill(p.wbbReserved)(false.B)))
  val ownerReg                 = RegInit(VecInit(Seq.fill(p.wbbReserved)(0.U(p.mshrBits.W))))
  val maskReg                  = RegInit(VecInit(Seq.fill(p.wbbReserved)(0.U(p.beatCount.W))))
  val taskReg                  = RegInit(VecInit(Seq.fill(p.wbbReserved)(0.U.asTypeOf(new TaskBundle(p)))))
  val drainSentReg             = RegInit(VecInit(Seq.fill(p.wbbReserved)(false.B)))
  def inPool(id:   UInt): Bool = id >= p.mshrCount.U && id < p.wbbEntries.U
  def poolSlot(id: UInt): UInt = (id - p.mshrCount.U)(slotBits - 1, 0)
  val fullMask                 = Fill(p.beatCount, 1.U(1.W))

  val rspSlot  = poolSlot(io.snoopResp.bits.txnID)
  val rspMatch = io.snoopResp.valid && inPool(io.snoopResp.bits.txnID) &&
    validReg(rspSlot) && snoopReg(rspSlot)
  io.snoopRespToMSHR.valid      := rspMatch
  io.snoopRespToMSHR.bits       := io.snoopResp.bits
  io.snoopRespToMSHR.bits.txnID := ownerReg(rspSlot)

  val datSlot    = poolSlot(io.dataResp.bits.txnID)
  val isSnoopDat = io.dataResp.bits.opcode === CompactCHIOpcode.Dat.SnpRespData
  val isWbfDat   = io.dataResp.bits.opcode === CompactCHIOpcode.Dat.CopyBackWrData
  val dataMatch  = io.dataResp.valid && inPool(io.dataResp.bits.txnID) &&
    io.dataResp.bits.dataID < p.beatCount.U && validReg(datSlot) &&
    Mux(snoopReg(datSlot), isSnoopDat, isWbfDat)
  val beatMask   = UIntToOH(io.dataResp.bits.dataID, p.beatCount)
  io.writeBack.valid            := dataMatch
  io.writeBack.bits.id          := io.dataResp.bits.txnID
  io.writeBack.bits.beatMask    := beatMask
  io.writeBack.bits.data.data.foreach(_ := io.dataResp.bits.data)
  io.snoopDataToMSHR.valid      := dataMatch && snoopReg(datSlot)
  io.snoopDataToMSHR.bits       := io.dataResp.bits
  io.snoopDataToMSHR.bits.txnID := ownerReg(datSlot)

  val retires  = VecInit(
    (0 until p.wbbReserved).map(i =>
      (rspMatch && rspSlot === i.U) ||
        (io.snoopDataDone.valid && inPool(io.snoopDataDone.bits) && poolSlot(io.snoopDataDone.bits) === i.U) ||
        (io.drainDone.valid && inPool(io.drainDone.bits) && poolSlot(io.drainDone.bits) === i.U)
    )
  )
  val freeMask = VecInit((0 until p.wbbReserved).map(i => !validReg(i) || retires(i))).asUInt
  io.freeCount := PopCount(freeMask)

  val snoopQueue = Module(new Queue(new CCHISnoopTask(c), 4))
  io.occupancy := PopCount(validReg) // Include Snoop and WBF reservations, even when releasing this cycle.
  io.queued    := snoopQueue.io.count
  val snoopSlot     = PriorityEncoder(freeMask)
  // Preserve reservations for accepted WBF tasks and one waiting WBF.
  val snoopCapacity = io.freeCount > (io.inflightWbf +& io.wbfPending.asUInt)
  snoopQueue.io.enq.valid           := io.snoopIn.valid && snoopCapacity
  snoopQueue.io.enq.bits            := io.snoopIn.bits
  snoopQueue.io.enq.bits.snoopTxnID := p.mshrCount.U + snoopSlot
  io.snoopIn.ready                  := snoopQueue.io.enq.ready && snoopCapacity
  io.snoopOut                       <> snoopQueue.io.deq
  val snoopAlloc = io.snoopIn.fire
  io.snoopAlloc.valid       := snoopAlloc
  io.snoopAlloc.bits.owner  := io.snoopIn.bits.snoopTxnID
  io.snoopAlloc.bits.dataId := p.mshrCount.U + snoopSlot
  val wbfFreeMask = freeMask & ~Mux(snoopAlloc, UIntToOH(snoopSlot, p.wbbReserved), 0.U)
  val wbfSlot     = PriorityEncoder(wbfFreeMask)
  io.allocId := p.mshrCount.U + wbfSlot

  val drainCandidates = VecInit(
    (0 until p.wbbReserved).map(i => validReg(i) && !snoopReg(i) && maskReg(i) === fullMask && !drainSentReg(i))
  )
  val drainHeld       = RegInit(false.B)
  val drainHeldSlot   = RegInit(0.U(slotBits.W))
  val drainSlot       = Mux(drainHeld, drainHeldSlot, PriorityEncoder(drainCandidates))
  io.drainTask.valid               := drainHeld || drainCandidates.asUInt.orR
  io.drainTask.bits                := taskReg(drainSlot)
  io.drainTask.bits.mshrTask       := true.B
  io.drainTask.bits.drainWriteBack := true.B
  io.drainTask.bits.writeBackId    := p.mshrCount.U + drainSlot
  when(io.drainTask.valid && !io.drainTask.ready) {
    drainHeld     := true.B
    drainHeldSlot := drainSlot
  }
  when(io.drainTask.fire) {
    drainHeld               := false.B
    drainSentReg(drainSlot) := true.B
  }

  when(dataMatch) {
    assert(!(maskReg(datSlot) & beatMask).orR, "duplicate upstream data beat")
    maskReg(datSlot)                  := maskReg(datSlot) | beatMask
    taskReg(datSlot).traceTag         := taskReg(datSlot).traceTag || io.dataResp.bits.traceTag
    taskReg(datSlot).upstreamTraceTag := taskReg(datSlot).upstreamTraceTag || io.dataResp.bits.traceTag
    taskReg(datSlot).denied           := taskReg(datSlot).denied || io.dataResp.bits.respErr === CompactCHIRespErr.NDERR
    taskReg(datSlot).corrupt          := taskReg(datSlot).corrupt ||
      io.dataResp.bits.respErr === CompactCHIRespErr.DERR || io.dataResp.bits.respErr === CompactCHIRespErr.NDERR
  }
  for (i <- 0 until p.wbbReserved) {
    when(retires(i)) {
      validReg(i)     := false.B
      maskReg(i)      := 0.U
      drainSentReg(i) := false.B
    }
  }
  when(snoopAlloc) {
    validReg(snoopSlot)          := true.B
    snoopReg(snoopSlot)          := true.B
    ownerReg(snoopSlot)          := io.snoopIn.bits.snoopTxnID
    maskReg(snoopSlot)           := 0.U
    drainSentReg(snoopSlot)      := false.B
    taskReg(snoopSlot)           := 0.U.asTypeOf(new TaskBundle(p))
    taskReg(snoopSlot).srcID     := io.snoopIn.bits.targetID
    taskReg(snoopSlot).chiOpcode := io.snoopIn.bits.chiOpcode
  }
  when(io.alloc.valid) {
    assert(wbfFreeMask.orR, "WBF accepted without a reserved buffer slot")
    validReg(wbfSlot)     := true.B
    snoopReg(wbfSlot)     := false.B
    maskReg(wbfSlot)      := 0.U
    drainSentReg(wbfSlot) := false.B
    taskReg(wbfSlot)      := io.alloc.bits
    taskReg(wbfSlot).dbID := io.allocId
  }

  for (i <- 0 until p.wbbReserved) {
    io.info(i).valid      := validReg(i) && !snoopReg(i)
    io.info(i).bits.valid := io.info(i).valid
    io.info(i).bits.set   := taskReg(i).set
    io.info(i).bits.tag   := taskReg(i).tag
  }
  when(io.snoopResp.valid) {
    assert(rspMatch, "SnpResp does not match a live reservation")
    assert(maskReg(rspSlot) === 0.U, "SnpResp follows a data-bearing response")
    assert(io.snoopResp.bits.srcID === taskReg(rspSlot).srcID, "SnpResp source mismatch")
  }
  when(io.dataResp.valid) {
    assert(dataMatch, "upstream data does not match a live reservation")
    assert(
      !isSnoopDat || taskReg(datSlot).chiOpcode =/= CompactCHIOpcode.Snp.SnpMakeInvalid,
      "SnpMakeInvalid must not receive data",
    )
    assert(io.dataResp.bits.srcID === taskReg(datSlot).srcID, "upstream data source mismatch")
  }
  when(io.snoopDataDone.valid) {
    val slot = poolSlot(io.snoopDataDone.bits)
    assert(
      inPool(io.snoopDataDone.bits) && validReg(slot) && snoopReg(slot) && maskReg(slot) === fullMask,
      "Snoop data retired before MainPipe captured a complete line",
    )
  }
  when(io.drainDone.valid) {
    val slot = poolSlot(io.drainDone.bits)
    assert(
      inPool(io.drainDone.bits) && validReg(slot) && !snoopReg(slot) && drainSentReg(slot),
      "WBF reservation retired without a drain",
    )
  }
}
