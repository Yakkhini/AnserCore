// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.predecode

import chisel3._
import chisel3.util._
import utils.Mux1H
import ansercore.frontend.ifu.IFUBundle
import ansercore.frontend.ifu.IFUModule
import ansercore.frontend.FrontendHelper
import ansercore.frontend.CFIAttribute
import ansercore.frontend.bpu.ftb.TargetStatus
import utils.{LowMask, LowPriorityOH}

class PreDecode extends IFUModule with PreDecodeHelper with FrontendHelper {
  class PreDecodeIO extends IFUBundle {
    val req           = Input(new PreDecodeReq)
    val flush         = Input(Bool())
    val fire          = Input(Bool())
    val predecodeInfo = Output(new PredecodeInfo)
    val instEnd       = Output(Vec(FetchBlockNumSlots, Bool()))
  }
  val io = IO(new PreDecodeIO)

  // -------------------------alias-----------------------------//
  val inst         = io.req.inst
  val startPC      = io.req.fetchBlock.startPC
  val predictedEnd = io.req.fetchBlock.end
  val fire         = io.fire
  val flush        = io.flush

  // ---------------------------decode--------------------------//
  // Join slot zero to the saved low halfword when a 32-bit instruction spans two fetch blocks.
  val lastIsHalfRviReg = RegInit(false.B)
  val lastHalfRviReg   = Reg(UInt(16.W))

  val mayBeRvc = Wire(Vec(FetchBlockNumSlots, Bool()))
  val isRvc    = Wire(Vec(FetchBlockNumSlots, Bool()))
  val instEnd  = Wire(Vec(FetchBlockNumSlots, Bool()))
  val rawInst  = Wire(Vec(FetchBlockNumSlots, UInt(32.W)))

  instEnd(0) := lastIsHalfRviReg || mayBeRvc(0)
  isRvc(0)   := mayBeRvc(0) && !lastIsHalfRviReg
  rawInst(0) := Mux(
    lastIsHalfRviReg,
    Cat(inst(0), lastHalfRviReg),
    Cat(0.U(16.W), inst(0)),
  )

  for (i <- 1 until FetchBlockNumSlots) {
    val instStart = instEnd(i - 1)
    instEnd(i) := !instStart || mayBeRvc(i)
    isRvc(i)   := mayBeRvc(i) && instStart
    rawInst(i) := Mux(
      instStart,
      Cat(0.U(16.W), inst(i)),
      Cat(inst(i), inst(i - 1)),
    )
  }

  for (i <- 0 until FetchBlockNumSlots) {
    mayBeRvc(i) := isRVC(inst(i))
  }

  val cfiAttribute = VecInit(rawInst.zip(isRvc).map { case (raw, rvc) =>
    getCFIType(raw, rvc)
  })

  val fallThroughOffset = sequentialEndOffset(startPC)
  val fallThroughEndOH  = UIntToOH(fallThroughOffset, FetchBlockNumSlots)
  val validInstEnds     = LowMask(fallThroughEndOH, includeSelf = true) & instEnd.asUInt
  val branchEnds        = validInstEnds & VecInit(cfiAttribute.map(_.branch)).asUInt
  val jumpEnds          = validInstEnds & VecInit(cfiAttribute.map(cfi => cfi.jal || cfi.jalr)).asUInt
  val decodedEndOffset  = Mux(
    jumpEnds.orR,
    OHToUInt(LowPriorityOH(jumpEnds)),
    fallThroughOffset,
  )

  // Add the branch or JAL displacement to the instruction's first-halfword PC.
  def computeTarget(endOffset: UInt, isJal: Bool): UInt = {
    val raw          = rawInst(endOffset)
    val rvc          = isRvc(endOffset)
    val endPC        = startPC + endOffset
    val instPC       = Mux(rvc, endPC, endPC - 1.U)
    val displacement = Mux(isJal, getJalOffset(raw, rvc), getBrOffset(raw, rvc))
    instPC + displacement
  }

  val brSlot              = io.req.ftbSlots.brSlot
  val decodedBrSlotTarget = computeTarget(brSlot.offset, isJal = false.B)
  val brTargetMatches     = brSlot.lower === decodedBrSlotTarget(11, 0) &&
    brSlot.tarStat === TargetStatus.fromTarget(startPC, decodedBrSlotTarget, 12)
  val brSlotMismatch      = brSlot.valid && (brSlot.offset > decodedEndOffset ||
    !branchEnds(brSlot.offset) || !brTargetMatches)

  val tailSlot                = io.req.ftbSlots.tailSlot
  val tailCfi                 = cfiAttribute(tailSlot.offset)
  val tailTarget              = computeTarget(tailSlot.offset, isJal = tailCfi.jal)
  val tailBranchTargetMatches = tailSlot.lower(11, 0) === tailTarget(11, 0) &&
    tailSlot.tarStat === TargetStatus.fromTarget(startPC, tailTarget, 12)
  val tailJumpTargetMatches   = tailSlot.lower === tailTarget(19, 0) &&
    tailSlot.tarStat === TargetStatus.fromTarget(startPC, tailTarget, 20)
  // Indirect targets depend on rs1. Only their location and CFI attributes can be checked here.
  val tailSlotMismatch        = tailSlot.valid && (tailSlot.offset > decodedEndOffset ||
    !instEnd(tailSlot.offset) || tailSlot.cfiAttribute.asUInt =/= tailCfi.attribute.asUInt ||
    (tailCfi.branch && !tailBranchTargetMatches) || (tailCfi.jal && !tailJumpTargetMatches))

  val ftbAlias = brSlotMismatch || tailSlotMismatch

  when(fire && !flush && brSlot.valid && tailSlot.valid) {
    assert(brSlot.offset < tailSlot.offset, "FTB branch slot must precede tail slot")
  }

  val predictedSlotIsBranch = branchEnds(predictedEnd.endOffset)
  val useEarlierPrediction  = predictedEnd.endOffset < decodedEndOffset &&
    Mux(predictedEnd.taken, predictedSlotIsBranch, !ftbAlias)

  val finalOffset    = Mux(useEarlierPrediction, predictedEnd.endOffset, decodedEndOffset)
  val finalOffsetOH  = UIntToOH(finalOffset, FetchBlockNumSlots)
  val finalIsInst    = Mux1H(finalOffsetOH, instEnd)
  val finalCfi       = Mux1H(finalOffsetOH, cfiAttribute)
  val finalAttribute = Mux(finalIsInst, finalCfi.attribute, 0.U.asTypeOf(new CFIAttribute))

  val predictedBranchTaken = predictedEnd.taken && predictedSlotIsBranch && predictedEnd.endOffset === finalOffset

  val finalTaken = jumpEnds(finalOffset) || predictedBranchTaken

  val branchOrJalTarget = computeTarget(finalOffset, isJal = finalCfi.jal)
  // A later lookup supplies a newly discovered indirect target. Zero is a placeholder here.
  val indirectTarget    = predictedEnd.target
  val takenTarget       = Mux(finalCfi.jalr, indirectTarget, branchOrJalTarget)

  val endOffsetMismatch  = predictedEnd.endOffset =/= finalOffset
  val takenMismatch      = predictedEnd.taken =/= finalTaken
  val targetMismatch     = finalTaken && (predictedEnd.target =/= takenTarget)
  val needsIndirectTarge = finalAttribute.isIndirect && !predictedEnd.cfiAttribute.isIndirect
  val rasActionMismatch  =
    predictedEnd.cfiAttribute.rasAction =/= finalAttribute.rasAction

  val normalInfo = Wire(new PredecodeInfo)
  normalInfo.end.endOffset                      := finalOffset
  normalInfo.end.taken                          := finalTaken
  normalInfo.end.cfiAttribute                   := finalAttribute
  normalInfo.end.target                         := takenTarget
  normalInfo.redirectValid                      := endOffsetMismatch || takenMismatch || targetMismatch || needsIndirectTarge || rasActionMismatch
  normalInfo.ftbAlias                           := ftbAlias
  normalInfo.decodeDirectTail.valid             := finalIsInst && (finalCfi.jal || finalCfi.jalr)
  normalInfo.decodeDirectTail.bits.offset       := finalOffset
  normalInfo.decodeDirectTail.bits.cfiAttribute := finalAttribute
  normalInfo.decodeDirectTail.bits.lower        := branchOrJalTarget(19, 0)
  normalInfo.decodeDirectTail.bits.tarStat      := TargetStatus.fromTarget(startPC, branchOrJalTarget, 20)
  normalInfo.isRVC                              := VecInit(isRvc.zip(instEnd).map { case (rvc, end) => rvc && end })

  val exceptionInfo = WireDefault(0.U.asTypeOf(new PredecodeInfo))
  // The fault ends at slot 0. A carried low half places its instruction PC one slot earlier.
  exceptionInfo.isRVC(0) := !lastIsHalfRviReg

  io.predecodeInfo := Mux(io.req.hasException, exceptionInfo, normalInfo)
  io.instEnd       := Mux(io.req.hasException, 1.U.asTypeOf(instEnd), instEnd)

  when(flush) {
    lastIsHalfRviReg := false.B
  }.elsewhen(fire) {
    lastIsHalfRviReg := !finalIsInst
    lastHalfRviReg   := Mux1H(finalOffsetOH, inst)
  }
}
