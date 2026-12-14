// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.ittage

import chisel3._
import chisel3.util._
import chisel3.util.random.LFSR

import utils.ReplacementPolicy
import utils.SaturateCounter
import utils.LowPriorityOH
import utils.HighMask

class ITTAGE extends ITTAGEModule with ITTAGEHelper {
  class ITTAGEIO extends ITTAGEBundle {
    val resetDown   = Output(Bool())
    val predictReq  = Flipped(Decoupled(new ITTAGEPredReq))
    val s2Fire      = Input(Bool())
    val s3PC        = Input(UInt(PCWidth.W))
    val s3PHR       = Input(new ITTAGEAllFoldedHistories)
    val meta        = Output(new ITTAGEMeta)
    val prediction  = Output(new ITTAGEPrediction)
    val ittageTrain = Flipped(Decoupled(new ITTAGETrain))
  }

  val io = IO(new ITTAGEIO)

  val predict = io.predictReq.bits
  val s2Fire  = io.s2Fire

  val tables        = TableInfos.map { tableInfo =>
    implicit val info = tableInfo
    Module(new ITTAGETable)
  }
  // Reset to zero. Use the alternate prediction when the high bit is set.
  val useAltOnNaVec = RegInit(VecInit(Seq.fill(NumUseAltOnNa) {
    0.U(UseAltOnNaWidth.W).asTypeOf(new SaturateCounter(UseAltOnNaWidth))
  }))
  val regions       = RegInit(VecInit.fill(RegionNums) {
    0.U.asTypeOf(new RegionEntry)
  })

  val regionReplacer = ReplacementPolicy(RegionReplacement, RegionNums)
  require(NumTables > 0 && NumTables <= 15, "allocation LFSR mask is 15 bit")

//----------------------train s0--------------------------------------//
  val s0Train      = io.ittageTrain.bits
  val s0TrainValid = io.ittageTrain.valid
  val s0TrainPC    = s0Train.startPC
  val s0TrainPHR   = s0Train.phr
  val s0TrainBank  = getBankMask(s0TrainPC)

  val resetDown   = tables.map(_.io.resetDown).reduce(_ && _)
  val s0TrainFire = io.ittageTrain.fire
  tables.zipWithIndex.foreach { case (table, tableIdx) =>
    implicit val info = TableInfos(tableIdx)
    table.io.trainReadReq.valid         := s0TrainFire
    table.io.trainReadReq.bits.bankMask := s0TrainBank
    table.io.trainReadReq.bits.setIdx   := getSetIndex(s0TrainPC, s0TrainPHR.hist(tableIdx))
  }

//----------------------train s1--------------------------------------//
  val s1TrainValid      = RegNext(s0TrainFire, false.B)
  val s1TrainPC         = RegEnable(s0TrainPC, s0TrainFire)
  val s1TrainPHR        = RegEnable(s0TrainPHR, s0TrainFire)
  val s1TrainMispredict = RegEnable(s0Train.mispredict, s0TrainFire)
  val s1TrainTarget     = RegEnable(s0Train.target, s0TrainFire)
  val s1TrainResp       = tables.map(_.io.trainReadResp)

//----------------------train s2--------------------------------------//
  val s2TrainValid      = RegNext(s1TrainValid, false.B)
  val s2TrainPC         = RegEnable(s1TrainPC, s1TrainValid)
  val s2TrainPHR        = RegEnable(s1TrainPHR, s1TrainValid)
  val s2TrainMispredict = RegEnable(s1TrainMispredict, s1TrainValid)
  val s2TrainTarget     = RegEnable(s1TrainTarget, s1TrainValid)
  val s2TrainResp       = s1TrainResp.map { resp =>
    RegEnable(resp, s1TrainValid)
  }

  val s2TrainBank                 = getBankMask(s2TrainPC)
  val s0TrainReady                = !(s2TrainValid && s2TrainBank === s0TrainBank)
  val s2TrainTags                 = getTags(s2TrainPC, s2TrainPHR)
  val s2TrainUseAltOnNaIdx        = s2TrainPC(UseAltOnNaIdxWidth - 1, 0)
  val s2TrainTargetInPCRegion     = getRegion(s2TrainTarget) === getRegion(s2TrainPC)
  private[this] val trainResolved = resolveTables(s2TrainResp, s2TrainTags)

  val s2Provider    = trainResolved.providerValid
  val s2Alt         = trainResolved.altValid
  val providerRight = targetMatches(trainResolved.providerEntry, s2TrainTarget, s2TrainTargetInPCRegion, regions)
  val providerWrong = !providerRight
  val altRight      = targetMatches(trainResolved.altEntry, s2TrainTarget, s2TrainTargetInPCRegion, regions)

  val oldCtr          = trainResolved.providerEntry.ctr
  val oldUseful       = trainResolved.providerEntry.useful
  val ctrNext         = Mux(providerRight, oldCtr + 1, oldCtr - 1)
  val usefulUp        = providerRight && !(s2Alt && altRight)
  val usefulDown      = providerWrong && (s2Alt && altRight) && oldCtr.isSaturateNegative
  val usefulNext      = Mux(usefulUp, oldUseful + 1, oldUseful - 1)
  // Saturated fields retain their values. Skip the write if the entire entry is unchanged.
  val ctrWrite        = Mux(
    providerRight,
    !oldCtr.isSaturatePositive,
    !oldCtr.isSaturateNegative,
  )
  val usefulWrite     = Mux(
    usefulUp,
    !oldUseful.isSaturatePositive,
    usefulDown && !oldUseful.isSaturateNegative,
  )
  val targetWrite     = providerWrong && oldCtr.isSaturateNegative
  val providerWriteEn = s2TrainValid && s2Provider && (ctrWrite || usefulWrite || targetWrite)

  val targetRegion = getRegion(s2TrainTarget)
  val targetOffset = getOffset(s2TrainTarget)

  val allocWays       = s2TrainResp.zip(trainResolved.wayHits).map { case (resp, hits) =>
    allocationWayOH(resp, hits)
  }
  val tableMask       = Mux(s2Provider, HighMask(trainResolved.providerOH), Fill(NumTables, true.B))
  val allocCandidate  = VecInit(allocWays.map(_.orR)).asUInt & tableMask
  val maskedCandidate = allocCandidate & LFSR(15)(NumTables - 1, 0)
  val allocOH         = LowPriorityOH(Mux(maskedCandidate.orR, maskedCandidate, allocCandidate))
  val doAlloc         = s2TrainValid && s2TrainMispredict && !(s2Provider && providerRight) && allocCandidate.orR

  val regionHit     = VecInit(regions.map(e => e.valid && e.region === targetRegion)).asUInt
  val regionEmpty   = VecInit(regions.map(e => !e.valid)).asUInt
  val chosenOH      = Mux(
    regionHit.orR,
    LowPriorityOH(regionHit),
    Mux(regionEmpty.orR, LowPriorityOH(regionEmpty), regionReplacer.getReplaceWayOH),
  )
  val chosenPointer = OHToUInt(chosenOH)

  val regionWrite = s2TrainValid && !s2TrainTargetInPCRegion && (s2Provider && targetWrite || doAlloc)

  when(regionWrite) {
    regions(chosenPointer).valid  := true.B
    regions(chosenPointer).region := targetRegion
    if (RegionReplacement != "random") {
      regionReplacer.update(chosenOH)
    }
  }

  val allocCtr           = SaturateCounter(ConfidenceCtrWidth, SaturateCounter.SaturateNegative(ConfidenceCtrWidth))
  val allocUseful        = SaturateCounter(UsefulCtrWidth, SaturateCounter.SaturateNegative(UsefulCtrWidth))
  val updatedCtr         = Mux(ctrWrite, ctrNext, oldCtr)
  val updatedUseful      = Mux(usefulWrite, usefulNext, oldUseful)
  val updatedOffset      = Mux(targetWrite, targetOffset, trainResolved.providerEntry.offset)
  val updatedUsePCRegion = Mux(targetWrite, s2TrainTargetInPCRegion, trainResolved.providerEntry.usePCRegion)
  val updatedPointer     = Mux(
    targetWrite && !s2TrainTargetInPCRegion,
    chosenPointer,
    trainResolved.providerEntry.pointer,
  )
  val allocPointer       = chosenPointer

  tables.zipWithIndex.foreach { case (table, tableIdx) =>
    implicit val info = TableInfos(tableIdx)
    val allocThis     = doAlloc && allocOH(tableIdx)
    val providerThis  = providerWriteEn && trainResolved.providerOH(tableIdx)
    val trainWrite    = Wire(new ITTAGETableWriteReq)

    trainWrite.bankMask          := s2TrainBank
    trainWrite.setIdx            := getSetIndex(s2TrainPC, s2TrainPHR.hist(tableIdx))
    if (NumWays > 1) {
      trainWrite.wayOH.get := Mux(allocThis, allocWays(tableIdx), trainResolved.wayHits(tableIdx))
    }
    trainWrite.entry.ctr         := Mux(allocThis, allocCtr, updatedCtr)
    trainWrite.entry.useful      := Mux(allocThis, allocUseful, updatedUseful)
    trainWrite.entry.tag         := Mux(allocThis, s2TrainTags(tableIdx), trainResolved.providerEntry.tag)
    trainWrite.entry.offset      := Mux(allocThis, targetOffset, updatedOffset)
    trainWrite.entry.usePCRegion := Mux(allocThis, s2TrainTargetInPCRegion, updatedUsePCRegion)
    trainWrite.entry.pointer     := Mux(allocThis, allocPointer, updatedPointer)

    table.io.trainWriteReq.valid := allocThis || providerThis
    table.io.trainWriteReq.bits  := trainWrite

    assert(
      !(allocThis && providerThis),
      "ittage provider update and allocate hit the same table",
    )
  }

  // The high bit selects the alternate. Increment when the alternate wins and decrement when the provider wins.
  val updateUseAltOnNa = s2TrainValid && s2Provider && s2Alt && oldCtr.isSaturateNegative && (providerRight ^ altRight)

  when(updateUseAltOnNa) {
    val oldUseAltOnNa = useAltOnNaVec(s2TrainUseAltOnNaIdx)
    useAltOnNaVec(s2TrainUseAltOnNaIdx) := Mux(altRight, oldUseAltOnNa + 1, oldUseAltOnNa - 1)
  }
//----------------------predict s0------------------------------------//
  val s0PredictPC                  = predict.startPC
  val s0PredictPHR                 = predict.predPHR
  val s0PredictBank                = getBankMask(s0PredictPC)
  val s0PredictTrainS0BankConflict = s0TrainValid && s0TrainBank === s0PredictBank
  val s0PredictTrainS2BankConflict = s2TrainValid && s2TrainBank === s0PredictBank
  val s0PredictReady               = !(s0PredictTrainS0BankConflict || s0PredictTrainS2BankConflict)
  val s0PredictFire                = io.predictReq.fire
  tables.zipWithIndex.foreach { case (table, tableIdx) =>
    implicit val info = TableInfos(tableIdx)
    table.io.readReq.valid         := s0PredictFire
    table.io.readReq.bits.bankMask := s0PredictBank
    table.io.readReq.bits.setIdx   := getSetIndex(s0PredictPC, s0PredictPHR.hist(tableIdx))
  }

//----------------------predict s1------------------------------------//
  val s1Table = tables.map(_.io.readResp)

//----------------------predict s2------------------------------------//
  val s2Table                       = s1Table.map { table =>
    RegEnable(table, s2Fire)
  }
  // ITTAGE's last prediction stage corresponds to BPU S3.
  val s3PredictTags                 = getTags(io.s3PC, io.s3PHR)
  val s3PredictPCRegion             = getRegion(io.s3PC)
  val s3PredictUseAltOnNaIdx        = io.s3PC(UseAltOnNaIdxWidth - 1, 0)
  private[this] val predictResolved = resolveTables(s2Table, s3PredictTags)

  val useAltOnNa          = useAltOnNaVec(s3PredictUseAltOnNaIdx)
  val useAltOnNaSelectAlt = useAltOnNa.isPositive
  val useAlt              = predictResolved.providerEntry.ctr.isSaturateNegative && useAltOnNaSelectAlt

  val prediction = Wire(new ITTAGEPrediction)
  prediction.targetValid := predictResolved.providerValid && (!useAlt || predictResolved.altValid)
  prediction.target      := Mux(
    useAlt,
    targetOf(predictResolved.altEntry, s3PredictPCRegion, regions),
    targetOf(predictResolved.providerEntry, s3PredictPCRegion, regions),
  )

  // On a correct prediction, reread only if a provider exists and its counter can still increase.
  val meta = Wire(new ITTAGEMeta)
  meta.needUpdate := predictResolved.providerValid && (!predictResolved.providerEntry.ctr.isSaturatePositive ||
    !predictResolved.providerEntry.useful.isSaturatePositive)

//----------------------output----------------------------------------//
  io.predictReq.ready  := s0PredictReady
  io.ittageTrain.ready := s0TrainReady
  io.resetDown         := resetDown
  io.meta              := meta
  io.prediction        := prediction
}
