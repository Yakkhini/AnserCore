// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.icache

import chisel3._
import chisel3.util._
import utils.{Rota, SinglePortSRAMTemplate}

class ICacheArray extends ICacheModule with ICacheHelper {
  class ICacheArrayIO extends ICacheBundle {
    val fencei         = Input(Bool())
    val lookupTagRead  = Flipped(new ICacheTagArrayReadIO)
    val refillTagRead  = Flipped(new ICacheTagArrayReadIO)
    val refillTagWrite = Flipped(Decoupled(new ICacheTagWrite))

    val fetchDataRead   = Flipped(new ICacheDataArrayReadIO)
    val refillDataWrite = Flipped(Decoupled(new ICacheDataWrite))
  }
  val io = IO(new ICacheArrayIO)

  // ----------------------- tag array ---------------------------------//
  def tagAddress(setIdx: UInt): (UInt, UInt) = {
    val bank = if (TagNumBanks == 1) 0.U else getTagBankIndex(setIdx)
    val row  = if (TagNumBanks == numSets) 0.U else getTagRowIndex(setIdx)
    (bank, row)
  }
  val (lookupBank, lookupRow)                = tagAddress(io.lookupTagRead.req.bits)
  val (refillReadBank, refillReadRow)        = tagAddress(io.refillTagRead.req.bits)
  val (refillWriteBank, refillWriteRow)      = tagAddress(io.refillTagWrite.bits.setIdx)
  val tagBanks                               = Seq.fill(TagNumBanks) {
    Module(
      new SinglePortSRAMTemplate(
        gen           = Vec(numWays, new ICacheTagEntry),
        set           = numSets / TagNumBanks,
        shouldReset   = true,
        externalReset = true,
      )
    )
  }
  // The equal-depth tag banks start and finish their reset sweeps together.
  val tagResetDown                           = tagBanks.head.io.resetDown.get
  // Each bank prioritizes writes, then refill reads, then lookup reads. Different banks can accept requests concurrently.
  io.refillTagWrite.ready    := tagResetDown
  io.refillTagRead.req.ready := tagResetDown && !(io.refillTagWrite.valid && refillReadBank === refillWriteBank)
  io.lookupTagRead.req.ready := tagResetDown && !(io.refillTagWrite.valid && lookupBank === refillWriteBank) &&
    !(io.refillTagRead.req.valid && lookupBank === refillReadBank)

  tagBanks.zipWithIndex.foreach { case (bank, idx) =>
    val lookupRead  = io.lookupTagRead.req.fire && lookupBank === idx.U
    val refillRead  = io.refillTagRead.req.fire && refillReadBank === idx.U
    val refillWrite = io.refillTagWrite.fire && refillWriteBank === idx.U
    bank.io.resetReq.get := io.fencei
    bank.io.en           := lookupRead || refillRead || refillWrite
    bank.io.wen          := refillWrite
    bank.io.addr         := Mux1H(
      Seq(
        refillWrite -> refillWriteRow,
        refillRead  -> refillReadRow,
        lookupRead  -> lookupRow,
      )
    )
    bank.io.wdata        := io.refillTagWrite.bits.tags
  }

  val tagBankResponses                                         = tagBanks.map(_.io.rdata)
  def tagResponse(bank: UInt, fire: Bool): Vec[ICacheTagEntry] =
    if (TagNumBanks == 1) tagBankResponses.head
    else VecInit(tagBankResponses)(RegEnable(bank, fire))
  io.lookupTagRead.resp := tagResponse(lookupBank, io.lookupTagRead.req.fire)
  io.refillTagRead.resp := tagResponse(refillReadBank, io.refillTagRead.req.fire)

  // ----------------------- data array --------------------------------//
  // A line write touches every bank of one way. A conflicting read retries as a whole.
  val dataWayConflict = (io.fetchDataRead.req.bits.readWayMask & io.refillDataWrite.bits.wayOH).orR
  io.refillDataWrite.ready   := true.B
  io.fetchDataRead.req.ready := !(io.refillDataWrite.valid && dataWayConflict)
  when(io.refillDataWrite.fire) {
    assert(PopCount(io.refillDataWrite.bits.wayOH) === 1.U)
  }

  val writeBankData = io.refillDataWrite.bits.data.asTypeOf(Vec(DataNumBanks, UInt(DataWidth.W)))
  val dataBanks     = Seq.fill(DataNumBanks, numWays) {
    Module(new SinglePortSRAMTemplate(gen = new ICacheDataEntry(DataWidth), set = numSets, holdRead = true))
  }
  val slotsPerBank  = DataBankBytes / MinInstBytes
  val startSlot     = io.fetchDataRead.req.bits.halfwordOffset
  for ((bank, bankIdx) <- dataBanks.zipWithIndex) {
    // A window intersects this bank when it starts in [firstStart, lastStart].
    val firstStart = (bankIdx * slotsPerBank - FetchBlockNumSlots + 1).max(0)
    val lastStart  = (bankIdx + 1) * slotsPerBank - 1
    val readBank   = io.fetchDataRead.req.fire && startSlot >= firstStart.U && startSlot <= lastStart.U
    for ((sram, wayIdx) <- bank.zipWithIndex) {
      val read  = readBank && io.fetchDataRead.req.bits.readWayMask(wayIdx)
      val write = io.refillDataWrite.fire && io.refillDataWrite.bits.wayOH(wayIdx)
      sram.io.en                    := read || write
      sram.io.wen                   := write
      sram.io.updateHeldOnWrite.get := io.refillDataWrite.bits.heldUpdate(wayIdx)
      sram.io.addr                  := Mux1H(
        Seq(
          write -> io.refillDataWrite.bits.setIdx,
          read  -> io.fetchDataRead.req.bits.setIdx,
        )
      )
      sram.io.wdata.data            := writeBankData(bankIdx)
    }
  }

  val respStartSlot    = RegEnable(startSlot, io.fetchDataRead.req.fire)
  val respFirstBank    = respStartSlot >> log2Ceil(slotsPerBank)
  val respFirstBankOH  = UIntToOH(respFirstBank, DataNumBanks)
  val respSlotInBank   = respStartSlot & (slotsPerBank - 1).U
  val respSlotInBankOH = UIntToOH(respSlotInBank, slotsPerBank)
  for (wayIdx <- 0 until numWays) {
    val bankData    = dataBanks.map(bank => bank(wayIdx).io.rdata.data)
    val windows     = bankData.indices.map { firstBank =>
      val banks = Rota(bankData, firstBank, Rota.Left).take(FetchBankCountMax)
      Cat(banks.reverse)
    }
    val window      = Mux1H(respFirstBankOH, windows)
    val windowSlots = window.asTypeOf(Vec(FetchBankCountMax * slotsPerBank, UInt((MinInstBytes * 8).W)))
    for (slotIdx <- 0 until FetchBlockNumSlots) {
      val candidates = Rota(windowSlots.toSeq, slotIdx, Rota.Left).take(slotsPerBank)
      io.fetchDataRead.resp(wayIdx)(slotIdx) := Mux1H(respSlotInBankOH, candidates)
    }
  }
}
