// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.ftb

import chisel3._
import chisel3.util._
import utils.Mux1H
import ansercore.frontend.{CFIAttribute, FrontendHelper}
import utils.LowPriorityOH

class FTB extends FTBModule with FTBHelper with FrontendHelper {
  class FTBIO extends FTBBundle {
    val s1PredictFire   = Input(Bool())
    val s2PredictPC     = Input(UInt(PCWidth.W))
    val s0PredictReq    = Flipped(Decoupled(new FTBPredReq))
    val s2PredictResult = Output(new FTBPrediction)
    val s2PredictMeta   = Output(new FTBSlots)
    val resetDown       = Output(Bool())
    val ftbTrain        = Flipped(Decoupled(new FTBTrain))
  }

  val io = IO(new FTBIO)

  val storage = Module(new FTBStorage)

  // Training S0 accepts an update and issues the SRAM read.
  val s0TrainReady  = Wire(Bool())
  val s0TrainReq    = io.ftbTrain.bits
  val s0TrainValid  = io.ftbTrain.valid
  val s0TrainBlock  = s0TrainReq.fetchBlock
  val s0TrainPC     = s0TrainBlock.startPC
  val s0TrainBank   = getBankMask(s0TrainPC)
  val s0TrainSetIdx = getSetIndex(s0TrainPC)
  // Each handshake uses a read port. Stall S0 during reset or an S2 write to the same bank.
  val s0TrainFire   = io.ftbTrain.fire
  val s0TrainSlots  = insertSlot(s0TrainReq.meta, s0TrainBlock)
  storage.io.trainReadReq.valid         := s0TrainFire
  storage.io.trainReadReq.bits.bankMask := s0TrainBank
  storage.io.trainReadReq.bits.setIdx   := s0TrainSetIdx

  // Training S1 receives the synchronous read response.
  // The way data arrives one cycle after the S0 read, alongside its address fields and pending slot.
  val s1TrainValid   = RegNext(s0TrainFire, false.B)
  val s1TrainBank    = RegEnable(s0TrainBank, s0TrainFire)
  val s1TrainSetIdx  = RegEnable(s0TrainSetIdx, s0TrainFire)
  val s1TrainTag     = RegEnable(getTag(s0TrainPC), s0TrainFire)
  val s1TrainSlots   = RegEnable(s0TrainSlots, s0TrainFire)
  val s1TrainEntries = storage.io.trainReadResp.byWay

  // Training S2 compares tags, selects the way and writes the entry.
  // Latch the way data, address fields and pending slot when S1 is valid.
  val s2TrainValid        = RegNext(s1TrainValid, false.B)
  val s2TrainSlots        = RegEnable(s1TrainSlots, s1TrainValid)
  val s2TrainEntries      = s1TrainEntries.map(RegEnable(_, s1TrainValid))
  val s2TrainBank         = RegEnable(s1TrainBank, s1TrainValid)
  val s2TrainSetIdx       = RegEnable(s1TrainSetIdx, s1TrainValid)
  val s2TrainTag          = RegEnable(s1TrainTag, s1TrainValid)
  // A read must observe older writes to its set before selecting a replacement way.
  val s1TrainSetConflict  = s1TrainValid && s1TrainBank === s0TrainBank && s1TrainSetIdx === s0TrainSetIdx
  val s2TrainBankConflict = s2TrainValid && s2TrainBank === s0TrainBank
  s0TrainReady := !(s1TrainSetConflict || s2TrainBankConflict)

  // Use the old entry for hit detection and way selection. The new slot comes from S0.
  storage.io.trainWriteReq.valid               := s2TrainValid
  storage.io.trainWriteReq.bits.bankMask       := s2TrainBank
  storage.io.trainWriteReq.bits.setIdx         := s2TrainSetIdx
  storage.io.trainWriteReq.bits.entry.tag      := s2TrainTag
  storage.io.trainWriteReq.bits.entry.brSlot   := s2TrainSlots.brSlot
  storage.io.trainWriteReq.bits.entry.tailSlot := s2TrainSlots.tailSlot

  if (NumWays > 1) {
    val s2TrainUsed        = VecInit(s2TrainEntries.map(_.occupied)).asUInt
    val s2TrainHits        = VecInit(s2TrainEntries.map(e => e.occupied && e.tag === s2TrainTag)).asUInt
    when(s2TrainValid) {
      assert(PopCount(s2TrainHits) <= 1.U, "FTB training tag matched multiple ways")
    }
    val randomReplacement  = ftbParameters.replacement.equalsIgnoreCase("random")
    val s2TrainSetOrdinal  = if (NumBanks == 1) s2TrainSetIdx else Cat(s2TrainSetIdx, OHToUInt(s2TrainBank))
    val policies           =
      Seq.fill(if (randomReplacement) 1 else NumBanks * NumSets)(Replacement)
    val s2TrainVictimWayOH =
      if (randomReplacement) policies.head.getReplaceWayOH
      else VecInit(policies.map(_.getReplaceWayOH))(s2TrainSetOrdinal)
    // Update the matching way on a hit. Allocate an empty way first, then use the replacement policy.
    val s2TrainWriteWayOH  =
      Mux(s2TrainHits.orR, s2TrainHits, Mux(s2TrainUsed.andR, s2TrainVictimWayOH, LowPriorityOH(~s2TrainUsed)))
    storage.io.trainWriteReq.bits.wayOH.get := s2TrainWriteWayOH

    if (!randomReplacement) {
      policies.zipWithIndex.foreach { case (policy, idx) =>
        when(s2TrainValid && s2TrainSetOrdinal === idx.U)(policy.update(s2TrainWriteWayOH))
      }
    }
  }

//----------------------predict s0------------------------------------//
  val s0PredictPC                  = io.s0PredictReq.bits.pc
  val s0PredictBank                = getBankMask(s0PredictPC)
  // Prediction waits for reset to finish. An S0 training read or S2 write takes the port in its bank.
  val s0PredictTrainS0BankConflict = s0TrainValid && (s0PredictBank === s0TrainBank)
  val s0PredictTrainS2BankConflict = s2TrainValid && (s0PredictBank === s2TrainBank)
  val s0PredictReady               = !(s0PredictTrainS0BankConflict || s0PredictTrainS2BankConflict)
  val s0PredictFire                = io.s0PredictReq.fire
  storage.io.predictReadReq.valid         := s0PredictFire
  storage.io.predictReadReq.bits.bankMask := s0PredictBank
  storage.io.predictReadReq.bits.setIdx   := getSetIndex(s0PredictPC)

//----------------------predict s1------------------------------------//
  val s1PredictEntries = storage.io.predictReadResp.byWay

//----------------------predict s2------------------------------------//
  val s2PredictEntries = s1PredictEntries.map(RegEnable(_, io.s1PredictFire))
  val s2PredictPC      = io.s2PredictPC
  val s2PredictTag     = getTag(s2PredictPC)
  val s2PredictHits    = s2PredictEntries.map(e => e.occupied && e.tag === s2PredictTag)
  val s2PredictEntry   = if (NumWays == 1) {
    Mux(s2PredictHits.head, s2PredictEntries.head, 0.U.asTypeOf(new FTBEntry))
  } else {
    Mux1H(s2PredictHits, s2PredictEntries)
  }

  val s2PredictBrSlot         = s2PredictEntry.brSlot
  val s2PredictTailSlot       = s2PredictEntry.tailSlot
  val s2PredictTailCondTarget = getTarget(s2PredictPC, s2PredictTailSlot.tarStat, s2PredictTailSlot.lower(11, 0))
  val s2PredictTailJumpTarget = getTarget(s2PredictPC, s2PredictTailSlot.tarStat, s2PredictTailSlot.lower)
  val s2SequentialEndOffset   = sequentialEndOffset(s2PredictPC)
  val s2BranchSlotAlias       = s2PredictBrSlot.valid && s2PredictBrSlot.offset > s2SequentialEndOffset
  val s2TailSlotAlias         = s2PredictTailSlot.valid && s2PredictTailSlot.offset > s2SequentialEndOffset
  val s2FTBAlias              = s2BranchSlotAlias || s2TailSlotAlias

  val s2PredictResult = Wire(new FTBPrediction)
  s2PredictResult.branchValid       := s2PredictBrSlot.valid && !s2FTBAlias
  s2PredictResult.branchOffset      := s2PredictBrSlot.offset
  s2PredictResult.branchTarget      := getTarget(s2PredictPC, s2PredictBrSlot.tarStat, s2PredictBrSlot.lower)
  s2PredictResult.tailCFIAttribute  := Mux(s2FTBAlias, CFIAttribute.none, s2PredictTailSlot.cfiAttribute)
  s2PredictResult.tailOffset        := s2PredictTailSlot.offset
  s2PredictResult.tailTarget        := Mux(
    s2PredictTailSlot.cfiAttribute.isConditional,
    s2PredictTailCondTarget,
    s2PredictTailJumpTarget,
  )
  s2PredictResult.fallThroughOffset := Mux(
    s2FTBAlias || !s2PredictTailSlot.valid,
    s2SequentialEndOffset,
    s2PredictTailSlot.offset,
  )

  // output
  io.s0PredictReq.ready                  := s0PredictReady
  io.s2PredictResult                     := s2PredictResult
  io.s2PredictMeta.brSlot                := s2PredictBrSlot
  io.s2PredictMeta.brSlot.valid          := s2PredictResult.branchValid
  io.s2PredictMeta.tailSlot              := s2PredictTailSlot
  io.s2PredictMeta.tailSlot.cfiAttribute := s2PredictResult.tailCFIAttribute
  io.ftbTrain.ready                      := s0TrainReady
  io.resetDown                           := storage.io.resetDown
}
