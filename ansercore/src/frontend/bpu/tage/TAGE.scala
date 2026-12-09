// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.tage

import chisel3._
import chisel3.util._
import utils.{HighMask, LowPriorityOH, Mux1H, SaturateCounter}

class TAGE extends TAGEModule with TAGEHelper {
  class TAGEIO extends TAGEBundle {
    val tageTrain  = Flipped(Decoupled(new TAGETrain))
    val predictReq = Flipped(Decoupled(new TAGEPredReq))
    val s1Fire     = Input(Bool())
    val s2PC       = Input(UInt(PCWidth.W))
    val s2PHR      = Input(new TAGEAllFoldedHistories)
    val s2Offset   = Input(Vec(NumBr, UInt(FetchBlockOffsetWidth.W)))
    val meta       = Output(Vec(NumBr, new TAGEMeta))
    val prediction = Output(Vec(NumBr, Bool()))
    val resetDown  = Output(Bool())
  }

  val io = IO(new TAGEIO)

  val tables    = TableInfos.map { tableInfo =>
    implicit val info = tableInfo
    Module(new TAGETable)
  }
  val baseTable = Module(new TAGEBase)
  val resetDown = tables.map(_.io.resetDown).reduce(_ && _) && baseTable.io.resetDown

  // Reset to zero. Use the alternate prediction when the high bit is set.
  val useAltOnNaVec = RegInit(VecInit(Seq.fill(NumUseAltOnNa) {
    0.U(UseAltOnNaWidth.W).asTypeOf(new SaturateCounter(UseAltOnNaWidth))
  }))

//----------------------train s0--------------------------------------//
  val s0Train              = io.tageTrain.bits
  val s0TrainValid         = io.tageTrain.valid
  val s0TrainPC            = s0Train.startPC
  val s0TrainPHR           = s0Train.phr
  val s0TrainBranches      = s0Train.branches
  val s0TrainBank          = getBankMask(s0TrainPC)
  val s0TrainHasMispredict = s0TrainBranches.map(branch => branch.valid && branch.mispredict).reduce(_ || _)
  val s0TrainRead          = io.tageTrain.fire && s0TrainHasMispredict
  val s0TrainDirectWrite   = io.tageTrain.fire && !s0TrainHasMispredict
  val s0TrainBaseSetIdx    = getBaseSetIndex(s0TrainPC)
  val s0TrainBaseTags      = getBaseTags(s0TrainPC, s0TrainPHR)
  val s0TrainTags          = s0TrainBranches.map(branch => getTags(s0TrainBaseTags, branch.offset))
  val s0TrainSetIndices    = TableInfos.zip(s0TrainPHR.hist).map { case (info, hist) =>
    getSetIndex(s0TrainPC, hist)(info)
  }

  for (((table, info), idx) <- tables.zip(TableInfos).zipWithIndex) {
    table.io.trainReadReq.valid         := s0TrainRead
    table.io.trainReadReq.bits.bankMask := s0TrainBank
    table.io.trainReadReq.bits.setIdx   := s0TrainSetIndices(idx)
  }
  baseTable.io.trainReadReq.valid         := s0TrainRead
  baseTable.io.trainReadReq.bits.bankMask := s0TrainBank
  baseTable.io.trainReadReq.bits.setIdx   := s0TrainBaseSetIdx

//----------------------train s1--------------------------------------//
  val s1TrainValid      = RegNext(s0TrainRead, false.B)
  val s1TrainPC         = RegEnable(s0TrainPC, s0TrainRead)
  val s1TrainPHR        = RegEnable(s0TrainPHR, s0TrainRead)
  val s1TrainBranches   = RegEnable(s0TrainBranches, s0TrainRead)
  val s1TrainTableResps = tables.map(_.io.trainReadResp)
  val s1TrainBaseCtrs   = baseTable.io.trainReadResp.entries

//----------------------train s2--------------------------------------//
  val s2TrainValid       = RegNext(s1TrainValid, false.B)
  val s2TrainPC          = RegEnable(s1TrainPC, s1TrainValid)
  val s2TrainPHR         = RegEnable(s1TrainPHR, s1TrainValid)
  val s2TrainBranches    = RegEnable(s1TrainBranches, s1TrainValid)
  val s2TrainBank        = getBankMask(s2TrainPC)
  val s2TrainTableResps  = s1TrainTableResps.map(RegEnable(_, s1TrainValid))
  val s2TrainBaseCtrs    = RegEnable(s1TrainBaseCtrs, s1TrainValid)
  val s2TrainBaseTags    = getBaseTags(s2TrainPC, s2TrainPHR)
  val s2TrainTags        = s2TrainBranches.map(branch => getTags(s2TrainBaseTags, branch.offset))
  val s2TrainSetIndices  = TableInfos.zip(s2TrainPHR.hist).map { case (info, hist) =>
    getSetIndex(s2TrainPC, hist)(info)
  }
  val s2TrainBaseSetIdx  = getBaseSetIndex(s2TrainPC)
  val s2TrainSelectorIdx = s2TrainPC(UseAltOnNaIdxWidth - 1, 0)
  val s2TrainResolved    = s2TrainTags.map(tags => resolveTables(s2TrainTableResps, tags))

  val s2TrainUseAltOnNa = useAltOnNaVec(s2TrainSelectorIdx).isPositive
  val s2TrainTaken      = s2TrainResolved.zip(s2TrainBaseCtrs).map { case (resolved, baseCtr) =>
    val useProvider = resolved.providerValid &&
      !(resolved.providerEntry.ctr.isWeak && s2TrainUseAltOnNa)
    Mux(useProvider, resolved.providerEntry.ctr.isPositive, resolved.alternateTaken(baseCtr))
  }
  val s2TrainFreeWays   = s2TrainTableResps.zipWithIndex.map { case (response, table) =>
    val usefulZero   = VecInit(response.byWay.map(_.useful.isSaturateNegative)).asUInt
    val matchingWays = s2TrainResolved
      .zip(s2TrainBranches)
      .map { case (resolved, branch) =>
        Mux(branch.valid, resolved.wayHits(table), 0.U)
      }
      .reduce(_ | _)
    usefulZero & ~matchingWays
  }
  val s2TrainAllocWays  = Wire(Vec(NumBr, Vec(NumTables, UInt(NumWays.W))))
  for (slot <- 0 until NumBr) {
    val resolved      = s2TrainResolved(slot)
    val branch        = s2TrainBranches(slot)
    val allocate      = s2TrainValid && branch.valid && branch.mispredict &&
      s2TrainTaken(slot) =/= branch.actualTaken
    val longerTables  = Mux(resolved.providerValid, HighMask(resolved.providerOH), Fill(NumTables, true.B))
    val availableWays = s2TrainFreeWays.zipWithIndex.map { case (free, table) =>
      (0 until slot).foldLeft(free)((ways, older) => ways & ~s2TrainAllocWays(older)(table))
    }
    val tableOH       = LowPriorityOH(longerTables & VecInit(availableWays.map(_.orR)).asUInt)
    for (table <- TableInfos.indices) {
      s2TrainAllocWays(slot)(table) := Mux(allocate && tableOH(table), LowPriorityOH(availableWays(table)), 0.U)
    }
  }

//----------------------S0 direct / S2 reread writeback---------------//
  val trainWriteValid       = s0TrainDirectWrite || s2TrainValid
  val trainWritePC          = Mux(s2TrainValid, s2TrainPC, s0TrainPC)
  val trainWritePHR         = Mux(s2TrainValid, s2TrainPHR, s0TrainPHR)
  val trainWriteBank        = Mux(s2TrainValid, s2TrainBank, s0TrainBank)
  val trainWriteBaseSetIdx  = getBaseSetIndex(trainWritePC)
  val trainWriteBranches    = Wire(Vec(NumBr, new TAGEBranchTrain))
  val trainWriteTags        = (0 until NumBr).map { slot =>
    (0 until NumTables).map { tableIdx =>
      Mux(s2TrainValid, s2TrainTags(slot)(tableIdx), s0TrainTags(slot)(tableIdx))
    }
  }
  val trainWriteSetIndices  = TableInfos.zip(trainWritePHR.hist).map { case (info, hist) =>
    getSetIndex(trainWritePC, hist)(info)
  }
  val trainWriteSelectorIdx = trainWritePC(UseAltOnNaIdxWidth - 1, 0)
  val trainWriteMeta        = Wire(Vec(NumBr, new TAGEMeta))
  val trainCounterWrite     = Wire(Vec(NumBr, Bool()))
  for (slot <- 0 until NumBr) {
    trainWriteBranches(slot) := Mux(s2TrainValid, s2TrainBranches(slot), s0TrainBranches(slot))
    trainWriteMeta(slot)     := Mux(
      s2TrainValid,
      s2TrainResolved(slot).toMeta(s2TrainBaseCtrs(slot), s2TrainTaken(slot)),
      s0TrainBranches(slot).meta,
    )
    trainCounterWrite(slot)  := trainWriteValid && trainWriteBranches(slot).valid &&
      trainWriteMeta(slot).countersNeedUpdate(trainWriteBranches(slot).actualTaken)
  }

  val trainBaseMask = VecInit(trainWriteMeta.zipWithIndex.map { case (meta, slot) =>
    trainCounterWrite(slot) && !meta.providerValid
  }).asUInt
  baseTable.io.trainWriteReq.valid         := trainBaseMask.orR
  baseTable.io.trainWriteReq.bits.bankMask := trainWriteBank
  baseTable.io.trainWriteReq.bits.setIdx   := trainWriteBaseSetIdx
  for ((meta, slot) <- trainWriteMeta.zipWithIndex) {
    val ctr = meta.baseCtr
    baseTable.io.trainWriteReq.bits.entry(slot) := Mux(trainWriteBranches(slot).actualTaken, ctr + 1, ctr - 1)
  }
  baseTable.io.trainWriteReq.bits.brMask   := trainBaseMask

  for (((table, info), tableIdx) <- tables.zip(TableInfos).zipWithIndex) {
    val write = Wire(new TAGETableWriteReq()(info))
    write.bankMask := trainWriteBank
    write.setIdx   := trainWriteSetIndices(tableIdx)
    val slotEntries = Wire(Vec(NumBr, new TAGETableEntry()(info)))
    val slotWays    = trainWriteMeta.zipWithIndex.map { case (meta, slot) =>
      val actualTaken     = trainWriteBranches(slot).actualTaken
      val providerWay     = if (NumWays == 1) 1.U(1.W) else UIntToOH(meta.providerTableWayIdx.get, NumWays)
      val update          = trainCounterWrite(slot) && meta.providerValid && meta.providerTableIdx === tableIdx.U
      val allocWays       = s2TrainAllocWays(slot)(tableIdx)
      val providerCorrect = meta.providerCtr.isPositive === actualTaken
      val nextUseful      =
        Mux(meta.diff, Mux(providerCorrect, meta.providerUseful + 1, meta.providerUseful - 1), meta.providerUseful)
      val initialCtr      =
        Mux(actualTaken, SaturateCounter.WeakPositive(TakenCtrWidth).U, SaturateCounter.WeakNegative(TakenCtrWidth).U)
      slotEntries(slot).tag          := trainWriteTags(slot)(tableIdx)
      slotEntries(slot).ctr.value    := Mux(
        allocWays.orR,
        initialCtr,
        Mux(actualTaken, meta.providerCtr + 1, meta.providerCtr - 1).value,
      )
      slotEntries(slot).useful.value := Mux(allocWays.orR, 0.U, nextUseful.value)
      Mux(update, providerWay, 0.U) | allocWays
    }
    val writeWays   = slotWays.reduce(_ | _)
    if (NumWays > 1) write.wayOH.get := writeWays
    for (way <- 0 until NumWays) {
      write.entries(way) := Mux1H(slotWays.map(_(way)), slotEntries.toSeq)
    }
    table.io.trainWriteReq.valid     := writeWays.orR
    table.io.trainWriteReq.bits      := write
  }

  // Both slots train the same selector. Apply their votes in program order, saturating at each step.
  val trainSelectorVotes = trainWriteMeta.zip(trainWriteBranches).map { case (meta, branch) =>
    branch.valid && meta.providerValid && meta.providerCtr.isWeak && meta.diff
  }
  val nextSelector       = trainWriteMeta.indices.foldLeft(useAltOnNaVec(trainWriteSelectorIdx)) { (ctr, slot) =>
    val altCorrect = trainWriteMeta(slot).providerCtr.isPositive =/= trainWriteBranches(slot).actualTaken
    Mux(trainSelectorVotes(slot), Mux(altCorrect, ctr + 1, ctr - 1), ctr)
  }
  when(trainWriteValid && trainSelectorVotes.reduce(_ || _)) {
    useAltOnNaVec(trainWriteSelectorIdx) := nextSelector
  }

  val s1TrainBankBusy  = s1TrainValid && getBankMask(s1TrainPC) === s0TrainBank
  val s2TrainBankBusy  = s2TrainValid && s2TrainBank === s0TrainBank
  val s2TrainWriteBusy = s2TrainValid && !s0TrainHasMispredict
  io.tageTrain.ready := resetDown && !s1TrainBankBusy && !s2TrainBankBusy && !s2TrainWriteBusy

//----------------------predict s0------------------------------------//
  val s0PredictFire                = io.predictReq.fire
  val s0PredictPC                  = io.predictReq.bits.pc
  val s0PredictPHR                 = io.predictReq.bits.predPHR
  val s0PredictBank                = getBankMask(s0PredictPC)
  val s0PredictTrainS0BankConflict = s0TrainValid && s0PredictBank === s0TrainBank
  val s0PredictTrainS2BankConflict = s2TrainValid && s0PredictBank === s2TrainBank
  val s0PredictReady               = !(s0PredictTrainS0BankConflict || s0PredictTrainS2BankConflict)

  tables.zip(TableInfos).zip(s0PredictPHR.hist).foreach { case ((table, info), hist) =>
    table.io.readReq.valid         := s0PredictFire
    table.io.readReq.bits.bankMask := s0PredictBank
    table.io.readReq.bits.setIdx   := getSetIndex(s0PredictPC, hist)(info)
  }
  baseTable.io.readReq.valid         := s0PredictFire
  baseTable.io.readReq.bits.bankMask := s0PredictBank
  baseTable.io.readReq.bits.setIdx   := getBaseSetIndex(s0PredictPC)

//----------------------predict s1------------------------------------//
  val s1PredictFire       = io.s1Fire
  val s1PredictTableResps = tables.map(_.io.readResp)
  val s1PredictBaseCtrs   = baseTable.io.readResp.entries

//----------------------predict s2------------------------------------//
  val s2PredictTableResps    = s1PredictTableResps.map(RegEnable(_, s1PredictFire))
  val s2PredictBaseCtrs      = RegEnable(s1PredictBaseCtrs, s1PredictFire)
  val s2PredictBaseTags      = getBaseTags(io.s2PC, io.s2PHR)
  val s2PredictOffsets       = io.s2Offset
  val s2PredictUseAltOnNaIdx = io.s2PC(UseAltOnNaIdxWidth - 1, 0)
  val s2PredictUseAltOnNa    = useAltOnNaVec(s2PredictUseAltOnNaIdx).isPositive
  for (slot <- 0 until NumBr) {
    val s2PredictTags          = getTags(s2PredictBaseTags, s2PredictOffsets(slot))
    val s2PredictResolved      = resolveTables(s2PredictTableResps, s2PredictTags)
    val s2PredictProviderTaken = s2PredictResolved.providerEntry.ctr.isPositive
    val s2PredictAltTaken      = s2PredictResolved.alternateTaken(s2PredictBaseCtrs(slot))
    val s2PredictUseProvider   = s2PredictResolved.providerValid &&
      !(s2PredictResolved.providerEntry.ctr.isWeak && s2PredictUseAltOnNa)
    val s2PredictTaken         = Mux(s2PredictUseProvider, s2PredictProviderTaken, s2PredictAltTaken)
    io.prediction(slot) := s2PredictTaken

    io.meta(slot) := s2PredictResolved.toMeta(s2PredictBaseCtrs(slot), s2PredictTaken)
  }

  io.predictReq.ready := s0PredictReady
  io.resetDown        := resetDown
}
