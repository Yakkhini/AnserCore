// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu

import chisel3._
import chisel3.util._

import ansercore.frontend.{BPUToFTQIO, CFIAttribute, CFIType, FTQToBPUIO, FetchBlock, RASAction}
import ansercore.frontend.bpu.ftb._
import ansercore.frontend.bpu.ittage._
import ansercore.frontend.bpu.phr._
import ansercore.frontend.bpu.ras._
import ansercore.frontend.bpu.tage._
import ansercore.frontend.bpu.uftb._
import ansercore.frontend.FetchBlockEnd

class BPU extends BPUModule {
  class BPUIO extends BPUBundle {
    val ctrl        = Input(new BPUCtrl)
    val resetVector = Input(UInt(PCWidth.W))
    val fromFTQ     = Flipped(new FTQToBPUIO)
    val toFTQ       = new BPUToFTQIO
  }
  val io = IO(new BPUIO)

  val ftb    = Module(new FTB)
  val tage   = Module(new TAGE)
  val ittage = Module(new ITTAGE)
  val uftb   = Module(new UFTB)
  val ras    = Module(new RAS)
  val phr    = Module(new PHR)

  val redirectValid = io.fromFTQ.redirect.valid
  val redirect      = io.fromFTQ.redirect.bits

  val s1Prediction = Wire(new FetchBlock)
  val s2Prediction = Wire(new FetchBlock)
  val s3Prediction = Wire(new FetchBlock)
  val s1Ready      = Wire(Bool())
  val s1Fire       = Wire(Bool())
  val s2Override   = Wire(Bool())
  val s3Override   = Wire(Bool())

  // S0 selects the PC and reads FTB and TAGE.
  val predictorsReady = ftb.io.resetDown && tage.io.resetDown && ittage.io.resetDown
  // Keep the selected PC while training occupies the read port. Advance it to S1 when the read fires.
  val pendingPC       = RegInit(io.resetVector)
  val s0PC            = MuxCase(
    pendingPC,
    Seq(
      redirectValid -> redirect.restartPC,
      s3Override    -> s3Prediction.nextPC,
      s2Override    -> s2Prediction.nextPC,
      s1Fire        -> s1Prediction.nextPC,
    ),
  )
  pendingPC := s0PC

  val s0Valid = predictorsReady && s1Ready

  val s0TAGECanGo = tage.io.predictReq.ready
  val s0FTBCanGo  = ftb.io.s0PredictReq.ready
  val s0CanGo     = s0FTBCanGo && s0TAGECanGo
  ftb.io.s0PredictReq.valid       := s0Valid && s0TAGECanGo
  ftb.io.s0PredictReq.bits.pc     := s0PC
  tage.io.predictReq.valid        := s0Valid && s0FTBCanGo
  tage.io.predictReq.bits.pc      := s0PC
  tage.io.predictReq.bits.predPHR := TAGEAllFoldedHistories.fromPHR(phr.io.predictionFoldedPHR)

  val s0ValidOut = s0Valid && s0CanGo
  val s0Fire     = s0ValidOut && s1Ready

  // S1 supplies the fast prediction and allocates an FTQ block.
  val s1Valid               = RegEnable(s0ValidOut, false.B, s1Ready)
  val s1Flush               = redirectValid || s3Override || s2Override
  val s1PC                  = RegEnable(s0PC, s0Fire)
  val s1PredictionFoldedPHR = RegEnable(phr.io.predictionFoldedPHR, s0Fire)
  uftb.io.s1PC := s1PC
  val s1CFI          = uftb.io.prediction.cfiAttribute
  val s1UseRASTarget = s1CFI.hasPop && ras.io.prediction.valid
  s1Prediction.startPC := s1PC
  s1Prediction.end     := uftb.io.prediction
  when(s1UseRASTarget) {
    s1Prediction.end.target := ras.io.prediction.bits
  }

  // S1 issues the indirect target lookup. S3 uses the result if the final CFI is indirect.
  val ftqReady     = io.toFTQ.s1FetchStartPC.ready
  val s1NeedITTAGE = s1CFI.needITTAGE && !s1UseRASTarget
  val s1CanGo      = !s1NeedITTAGE || ittage.io.predictReq.ready
  val s1ValidOut   = s1Valid && !s1Flush && s1CanGo

  s1Fire  := io.toFTQ.s1FetchStartPC.fire
  s1Ready := !s1Valid || s1Flush || s1CanGo && ftqReady

  io.toFTQ.s1FetchStartPC.valid := s1ValidOut
  io.toFTQ.s1FetchStartPC.bits  := s1PC

  ftb.io.s1PredictFire := s1Fire
  tage.io.s1Fire       := s1Fire

  phr.io.update.valid := s1Fire && s1Prediction.end.taken
  phr.io.update.bits  := PHRPath.fromFetchBlock(s1Prediction)
  ras.io.update.valid := s1Fire
  ras.io.update.bits  := RASOperation(s1Prediction)

  ittage.io.predictReq.valid        := s1Valid && !s1Flush && s1NeedITTAGE && ftqReady
  ittage.io.predictReq.bits.startPC := s1PC
  ittage.io.predictReq.bits.predPHR := ITTAGEAllFoldedHistories.fromPHR(s1PredictionFoldedPHR)

  // S2 takes the exit slots from the FTB and the direction from TAGE.
  val s2Valid               = RegNext(s1Fire, false.B)
  val s2Flush               = redirectValid || s3Override
  val s2PreviousPrediction  = RegEnable(s1Prediction, s1Fire)
  val s2PreviousUsedRAS     = RegEnable(s1UseRASTarget, s1Fire)
  val s2ITTAGERead          = RegEnable(s1NeedITTAGE, s1Fire)
  val s2FTQPtr              = RegEnable(io.fromFTQ.bpuPtr, s1Fire)
  val s2PredictionFoldedPHR = RegEnable(s1PredictionFoldedPHR, s1Fire)
  val s2RASCheckpoint       = RegEnable(ras.io.checkpoint, s1Fire)
  val s2PHRCheckpoint       = RegEnable(phr.io.checkpoint, s1Fire)
  val s2Fire                = s2Valid && !s2Flush

  val s2FTBPrediction = ftb.io.s2PredictResult

  val s2Tail        = s2FTBPrediction.tailCFIAttribute
  val s2FTBHit      = s2FTBPrediction.branchValid || !s2Tail.isNone
  val s2BranchTaken = s2FTBPrediction.branchValid && tage.io.prediction(0)
  val s2TailTaken   = s2Tail.hasUnconditional || (s2Tail.isConditional && tage.io.prediction(1))

  val s2PredictionEnd = Wire(new FetchBlockEnd)
  val s2PreviousEnd   = s2PreviousPrediction.end

  val s2UseRASTailTarget = s2PreviousUsedRAS && s2Tail.hasPop
  val s2TailTarget       = Mux(s2UseRASTailTarget, s2PreviousEnd.target, s2FTBPrediction.tailTarget)
  s2PredictionEnd.taken     := s2BranchTaken || s2TailTaken
  s2PredictionEnd.endOffset := Mux(s2BranchTaken, s2FTBPrediction.branchOffset, s2FTBPrediction.fallThroughOffset)
  s2PredictionEnd.target    := Mux(s2BranchTaken, s2FTBPrediction.branchTarget, s2TailTarget)
  val s2BranchAttribute = Wire(new CFIAttribute)
  s2BranchAttribute.cfiType    := CFIType.conditional
  s2BranchAttribute.rasAction  := RASAction.none
  s2PredictionEnd.cfiAttribute := Mux(s2BranchTaken, s2BranchAttribute, s2Tail)

  s2Prediction.startPC := s2PreviousPrediction.startPC
  s2Prediction.end     := Mux(s2FTBHit, s2PredictionEnd, s2PreviousEnd)

  val s2TakenMismatch     = s2PreviousEnd.taken ^ s2PredictionEnd.taken
  val s2OffsetMismatch    = s2PreviousEnd.endOffset =/= s2PredictionEnd.endOffset
  val s2TargetMismatch    = s2PreviousEnd.target =/= s2PredictionEnd.target
  val s2RASActionMismatch = s2PreviousEnd.cfiAttribute.rasAction =/= s2PredictionEnd.cfiAttribute.rasAction
  val s2PushAddrMismatch  = s2PredictionEnd.cfiAttribute.hasPush && s2OffsetMismatch
  val s2EndMismatch       =
    Mux(s2PredictionEnd.taken, s2TargetMismatch || s2RASActionMismatch || s2PushAddrMismatch, s2OffsetMismatch)

  s2Override := s2Fire && s2FTBHit && (s2TakenMismatch || s2EndMismatch)

  ftb.io.s2PredictPC := s2Prediction.startPC
  tage.io.s2PC       := s2Prediction.startPC
  tage.io.s2PHR      := TAGEAllFoldedHistories.fromPHR(s2PredictionFoldedPHR)
  tage.io.s2Offset   := VecInit(Seq(s2FTBPrediction.branchOffset, s2FTBPrediction.tailOffset))
  ittage.io.s2Fire   := s2Fire

  // S3 corrects indirect targets using RAS or ITTAGE.
  val s3Valid         = RegNext(s2Fire, false.B)
  val s3RASCheckpoint = RegEnable(s2RASCheckpoint, s2Fire)
  val s3PHRCheckpoint = RegEnable(s2PHRCheckpoint, s2Fire)
  val s3FTBMeta       = RegEnable(ftb.io.s2PredictMeta, s2Fire)
  val s3TAGEMeta      = RegEnable(tage.io.meta, s2Fire)
  val s3FTQPtr        = RegEnable(s2FTQPtr, s2Fire)
  val s3Previous      = RegEnable(s2Prediction, s2Fire)
  val s3ITTAGERead    = RegEnable(s2ITTAGERead, s2Fire)
  val s3ITTAGEPHR     = RegEnable(ITTAGEAllFoldedHistories.fromPHR(s2PredictionFoldedPHR), s2Fire)

  val s3UseITTAGE = s3ITTAGERead && s3Previous.end.cfiAttribute.needITTAGE &&
    ittage.io.prediction.targetValid
  s3Prediction.startPC          := s3Previous.startPC
  s3Prediction.end.endOffset    := s3Previous.end.endOffset
  s3Prediction.end.taken        := s3Previous.end.taken
  s3Prediction.end.cfiAttribute := s3Previous.end.cfiAttribute
  s3Prediction.end.target       := Mux(s3UseITTAGE, ittage.io.prediction.target, s3Previous.end.target)
  s3Override                    := s3Valid && s3Prediction.end.taken && s3Prediction.end.target =/= s3Previous.end.target
  ittage.io.s3PC                := s3Prediction.startPC
  ittage.io.s3PHR               := s3ITTAGEPHR

  // Restore the checkpoint preceding the block, then apply the corrected block.
  val recoverValid          = redirectValid || s3Override || s2Override
  val recoverBlock          = MuxCase(s2Prediction, Seq(redirectValid -> redirect.fetchBlock, s3Override -> s3Prediction))
  val recoveryPHRCheckpoint =
    MuxCase(s2PHRCheckpoint, Seq(redirectValid -> redirect.checkpoint.phr, s3Override -> s3PHRCheckpoint))
  val recoveryRASCheckpoint =
    MuxCase(s2RASCheckpoint, Seq(redirectValid -> redirect.checkpoint.ras, s3Override -> s3RASCheckpoint))
  phr.io.recover.valid := recoverValid
  phr.io.recover.bits   := PHRRecovery(recoveryPHRCheckpoint, recoverBlock)
  ras.io.recovery.valid := recoverValid
  ras.io.recovery.bits  := RASRecovery(recoverBlock, recoveryRASCheckpoint)

  // FTQ can use this result during the same predecode that requests a redirect.
  io.toFTQ.s3Update.valid                  := s3Valid
  io.toFTQ.s3Update.bits.ftqPtr            := s3FTQPtr
  io.toFTQ.s3Update.bits.end               := s3Prediction.end
  io.toFTQ.s3Update.bits.overridesPrevious := s3Override
  io.toFTQ.s3Update.bits.meta.ftb          := s3FTBMeta
  io.toFTQ.s3Update.bits.meta.tage         := s3TAGEMeta
  io.toFTQ.s3Update.bits.meta.ittage       := ittage.io.meta
  io.toFTQ.s3Update.bits.meta.phr          := s3PHRCheckpoint
  io.toFTQ.s3Update.bits.meta.ras          := s3RASCheckpoint

  // All selected predictors accept the commit on the same cycle.
  val commit = io.fromFTQ.train.bits
  phr.io.trainCheckpoint := commit.meta.phr
  val ftbTrain         = FTBTrain.fromCommit(commit)
  val tageTrain        = TAGETrain.fromCommit(commit, phr.io.trainFoldedPHR)
  val ittageTrain      = ITTAGETrain.fromCommit(commit, phr.io.trainFoldedPHR)
  val ftbTrainReady    = !ftbTrain.valid || ftb.io.ftbTrain.ready
  val tageTrainReady   = !tageTrain.valid || tage.io.tageTrain.ready
  val ittageTrainReady = !ittageTrain.valid || ittage.io.ittageTrain.ready
  io.fromFTQ.train.ready      := ftbTrainReady && tageTrainReady && ittageTrainReady
  ftb.io.ftbTrain.valid       := io.fromFTQ.train.valid && ftbTrain.valid && tageTrainReady && ittageTrainReady
  ftb.io.ftbTrain.bits        := ftbTrain.bits
  tage.io.tageTrain.valid     := io.fromFTQ.train.valid && tageTrain.valid && ftbTrainReady && ittageTrainReady
  tage.io.tageTrain.bits      := tageTrain.bits
  ittage.io.ittageTrain.valid := io.fromFTQ.train.valid && ittageTrain.valid && ftbTrainReady && tageTrainReady
  ittage.io.ittageTrain.bits  := ittageTrain.bits
  ras.io.train.valid          := io.fromFTQ.train.fire
  ras.io.train.bits           := RASOperation(commit.fetchBlock)

}
