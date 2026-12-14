// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.ibuffer

import chisel3._
import chisel3.util._
import utils.{Mux1H, OneHotQueuePtr}
import ansercore.frontend.FrontendExcept
import ansercore.frontend.ftq.FTQPosition

class IBuffer extends IBufferModule with IBufferHelper {
  class IBufferIO extends IBufferBundle {
    val flush = Input(Bool())
    val enq   = Flipped(Decoupled(new IBufferReq))
    val deq   = Vec(DecodeWidth, Decoupled(new InstPacket))
  }
  val io = IO(new IBufferIO)

  // -----------------------alias------------------------------
  val flush    = io.flush
  val enqValid = io.enq.valid
  val enq      = io.enq.bits
  val enqFire  = io.enq.fire

  // -----------------------memory-----------------------------
  val ibuffer         = Reg(Vec(IBufferSize, new IBufferEntry))
  val headPosition    = RegInit(0.U.asTypeOf(new FTQPosition))
  val enqBankPtr      = RegInit(OneHotQueuePtr.zero(NumWriteBanks))
  val enqRowPtr       = RegInit(OneHotQueuePtr.zero(WriteBankDepth))
  val deqBankPtr      = RegInit(OneHotQueuePtr.zero(NumReadBanks))
  val deqRowPtr       = RegInit(OneHotQueuePtr.zero(ReadBankDepth))
  // Keep one pending exception separately and associate it with the first slot of its block at enqueue.
  val exceptEntry     = RegInit(0.U.asTypeOf(new IBufferExceptionEntry))
  val exceptArmed     = RegInit(false.B)
  val numEntries      = RegInit(0.U(IBufferCountWidth.W))
  val instPacket      = Reg(Vec(DecodeWidth, new InstPacket))
  val instPacketValid = RegInit(VecInit.fill(DecodeWidth)(false.B))

  val ibufferEmpty = numEntries === 0.U

  // -----------------------read window------------------------
  val ibufferRead       = readWindow(ibuffer, deqBankPtr.valueOH, deqRowPtr.valueOH)
  val ibufferReadValid  = VecInit((0 until NumReadBanks).map(pos => numEntries > pos.U))
  val exceptStall       = FrontendExcept.isException(exceptEntry.except)
  val exceptionEntryOH  = VecInit(ibuffer.indices.map { entry =>
    exceptEntry.rowPtr(entry / NumWriteBanks) && exceptEntry.bankPtr(entry % NumWriteBanks)
  })
  val readExceptionHits = readWindow(exceptionEntryOH, deqBankPtr.valueOH, deqRowPtr.valueOH)
  val bufferSlotExcept  = Wire(Vec(NumReadBanks, FrontendExcept()))
  for (pos <- 0 until NumReadBanks) {
    val atExcept = exceptArmed && readExceptionHits(pos)
    bufferSlotExcept(pos) := Mux(atExcept, exceptEntry.except, FrontendExcept.none)
  }

  val bufferAssembler = Module(new IBufferAssembler)
  bufferAssembler.headPosition := headPosition
  bufferAssembler.slots        := ibufferRead
  bufferAssembler.slotValid    := ibufferReadValid
  bufferAssembler.slotExcept   := bufferSlotExcept
  val bufferAsm = bufferAssembler.assembled

  val deqHas        = instPacketValid.asUInt.orR
  val deqReady      = VecInit(io.deq.zip(instPacketValid).map { case (port, hold) =>
    !hold || port.ready
  }).asUInt.andR
  val deqFire       = deqHas && deqReady && !flush
  val deqCanLoad    = !flush && (!deqHas || deqFire)
  val bufferPopFire = deqCanLoad && !ibufferEmpty && bufferAsm.popCount =/= 0.U

  // When the FIFO is empty and the output can accept data, bypass to dequeue and store the remaining slots.
  val enqEntries      = Wire(Vec(FetchBlockNumSlots, new IBufferEntry))
  for (slot <- enqEntries.indices) {
    enqEntries(slot).slot               := enq.slots(slot)
    enqEntries(slot).instEnd            := enq.slotInstEnd(slot)
    enqEntries(slot).isLastInFetchBlock := slot.U === enq.lastSlotOffset
  }
  val bypassAssembler = Module(new IBufferAssembler)
  bypassAssembler.headPosition.ptr    := enq.ftqPtr
  bypassAssembler.headPosition.offset := 0.U
  for (slot <- 0 until NumReadBanks) {
    bypassAssembler.slots(slot)      := enqEntries(slot)
    bypassAssembler.slotValid(slot)  := slot.U <= enq.lastSlotOffset
    bypassAssembler.slotExcept(slot) := (if (slot == 0) enq.except else FrontendExcept.none)
  }
  val bypassAsm = bypassAssembler.assembled
  val wantBypass    = ibufferEmpty && deqCanLoad && enqValid
  val bypassPopUsed = Mux(wantBypass, bypassAsm.popCount, 0.U)
  val enqCount      = enq.lastSlotOffset +& 1.U
  val storedCount   = enqCount - bypassPopUsed
  val freeing       = Mux(bufferPopFire, bufferAsm.popCount, 0.U)
  val incoming      = Mux(enqValid, storedCount, 0.U)
  // A pending exception blocks new fetch blocks until a flush clears it.
  val enqReady      = !flush && !exceptStall && (IBufferSize.U - numEntries +& freeing) >= incoming
  val loadBypass    = wantBypass && enqFire && bypassAsm.popCount =/= 0.U
  io.enq.ready := enqReady
  // For an empty FIFO, sample the first slot stored after the prefix bypassed to the output registers.
  when(ibufferEmpty && enqFire && storedCount =/= 0.U) {
    headPosition.ptr    := enq.ftqPtr
    headPosition.offset := bypassPopUsed
  }.elsewhen(bufferPopFire) {
    headPosition := bufferAssembler.nextHeadPosition
  }
  // The final slot may hold the low half of a 32-bit instruction. A clear instEnd marks it for assembly with the next half.

  // -----------------------write------------------------------
  val slotWriteValid = VecInit(enqEntries.indices.map { slot =>
    enqFire && slot.U >= bypassPopUsed && slot.U <= enq.lastSlotOffset
  })
  for (entry <- ibuffer.indices) {
    val bank        = entry % NumWriteBanks
    val row         = entry / NumWriteBanks
    // Slot s lands here when the write pointer is s entries before (row, bank).
    val slotWriteEn = VecInit(enqEntries.indices.map { slot =>
      val startBank = (bank - slot + NumWriteBanks) % NumWriteBanks
      val startRow  = if (slot <= bank) row else (row + WriteBankDepth - 1) % WriteBankDepth
      slotWriteValid(slot) && enqBankPtr.valueOH(startBank) && enqRowPtr.valueOH(startRow)
    })
    when(slotWriteEn.asUInt.orR) {
      ibuffer(entry) := Mux1H(slotWriteEn, enqEntries)
    }
  }

  val storedFire                    = Mux(enqFire, storedCount, 0.U)
  // A bypassed prefix occupies no registers. Both pointers advance past it.
  val enqAdvance                    = Mux(enqFire, enqCount, 0.U)
  val deqAdvance                    = Mux(loadBypass, bypassPopUsed, freeing)
  val (enqBankNext, enqBankWrapped) = enqBankPtr.advanceWithWrap(enqAdvance)
  val (deqBankNext, deqBankWrapped) = deqBankPtr.advanceWithWrap(deqAdvance)

  when(flush) {
    exceptEntry := 0.U.asTypeOf(new IBufferExceptionEntry)
    exceptArmed := false.B
  }.elsewhen(enqFire && FrontendExcept.isException(enq.except)) {
    exceptEntry.except  := enq.except
    exceptEntry.bankPtr := enqBankPtr.valueOH
    exceptEntry.rowPtr  := enqRowPtr.valueOH
    // If the starting slot bypassed the FIFO, its pointer cannot identify a buffered slot.
    exceptArmed         := bypassPopUsed === 0.U
  }

  when(flush) {
    enqBankPtr := OneHotQueuePtr.zero(NumWriteBanks)
    enqRowPtr  := OneHotQueuePtr.zero(WriteBankDepth)
    deqBankPtr := OneHotQueuePtr.zero(NumReadBanks)
    deqRowPtr  := OneHotQueuePtr.zero(ReadBankDepth)
    numEntries := 0.U
  }.otherwise {
    enqBankPtr := enqBankNext
    deqBankPtr := deqBankNext
    when(enqBankWrapped)(enqRowPtr := enqRowPtr + 1.U)
    when(deqBankWrapped)(deqRowPtr := deqRowPtr + 1.U)
    val nextEntries = (numEntries +& storedFire) - freeing
    numEntries := nextEntries(IBufferCountWidth - 1, 0)
  }

  when(flush) {
    instPacketValid := 0.U.asTypeOf(instPacketValid)
  }.elsewhen(bufferPopFire) {
    instPacket      := bufferAsm.packet
    instPacketValid := bufferAsm.valid
  }.elsewhen(loadBypass) {
    instPacket      := bypassAsm.packet
    instPacketValid := bypassAsm.valid
  }.elsewhen(deqFire) {
    instPacketValid := 0.U.asTypeOf(instPacketValid)
  }

  // -----------------------output-----------------------------
  io.deq.zipWithIndex.foreach { case (deq, idx) =>
    deq.valid := instPacketValid(idx) && !flush
    deq.bits  := instPacket(idx)
  }
}
