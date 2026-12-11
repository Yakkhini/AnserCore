// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.ibuffer

import chisel3._
import chisel3.util._

import ansercore.frontend.FrontendExcept
import ansercore.frontend.ftq.FTQPosition

class AssembleResult extends IBufferBundle {
  val packet   = Vec(DecodeWidth, new InstPacket)
  val valid    = Vec(DecodeWidth, Bool())
  val popCount = UInt(log2Ceil(NumReadBanks + 1).W)
}

class IBufferAssembler extends RawModule with HasIBufferParameters {
  require(NumReadBanks == 2 * DecodeWidth)
  val slots            = IO(Input(Vec(NumReadBanks, new IBufferEntry)))
  val slotValid        = IO(Input(Vec(NumReadBanks, Bool())))
  val slotExcept       = IO(Input(Vec(NumReadBanks, FrontendExcept())))
  val headPosition     = IO(Input(new FTQPosition))
  val nextHeadPosition = IO(Output(new FTQPosition))
  val assembled        = IO(Output(new AssembleResult))

  // slotPosition(i) is the FTQ position after consuming the first i halfwords.
  // The extra entry gives the next head when the entire read window is consumed.
  val slotPosition = Wire(Vec(NumReadBanks + 1, new FTQPosition))
  slotPosition(0) := headPosition
  for (i <- 1 to NumReadBanks) {
    val precedingSlots = slots.take(i)
    // Each earlier block tail advances the FTQ pointer once. A tail at i still belongs to its block.
    slotPosition(i).ptr    := headPosition.ptr + PopCount(precedingSlots.map(_.isLastInFetchBlock))
    // With no earlier tail, continue from the head offset. Otherwise the nearest tail s wins:
    // slot s + 1 has offset zero, so slot i has offset i - s - 1.
    slotPosition(i).offset := MuxCase(
      headPosition.offset + i.U,
      (0 until i).reverse.map { s =>
        slots(s).isLastInFetchBlock -> (i - s - 1).U
      },
    )
  }

  // Lane k follows k instructions of one or two halfwords, so its low half is in slots k..2*k.
  // Bit j of laneStartOH selects slot k + j. The window includes one extra slot for the high half.
  val laneStartOH = Wire(MixedVec((0 until DecodeWidth).map(i => UInt((i + 1).W))))
  val laneIs32    = Wire(Vec(DecodeWidth, Bool()))
  laneStartOH(0) := 1.U
  for (lane <- 0 until DecodeWidth) {
    val windowIndices = lane to (2 * lane + 1)
    val slotWindow    = windowIndices.map(slots(_))
    val windowValid   = windowIndices.map(slotValid(_))
    val windowExcept  = windowIndices.map(slotExcept(_).asUInt)
    val startOH       = laneStartOH(lane)
    val lowSlots      = slotWindow.dropRight(1)
    val highSlots     = slotWindow.tail

    val start16OH = startOH & VecInit(lowSlots.indices.map { j =>
      windowValid(j) && lowSlots(j).instEnd
    }).asUInt
    val start32OH = startOH & VecInit(lowSlots.indices.map { j =>
      windowValid(j) && !lowSlots(j).instEnd && windowValid(j + 1) && highSlots(j).instEnd
    }).asUInt

    // Mark the last halfword of a complete instruction. A 32-bit instruction ends one slot later.
    val endOH = start16OH | (start32OH << 1)
    laneIs32(lane) := start32OH.orR

    val lowHalf  = Mux1H(startOH, lowSlots.map(_.slot))
    val highHalf = Mux1H(startOH, highSlots.map(_.slot))
    val packet   = Wire(new InstPacket)
    packet.inst := Cat(highHalf, lowHalf)
    val endPosition = Mux1H(endOH, windowIndices.map(slotPosition(_)))
    packet.ftqPtr             := endPosition.ptr
    packet.endOffset          := endPosition.offset
    packet.isLastInFetchBlock := Mux1H(endOH, slotWindow.map(_.isLastInFetchBlock))
    val lowExcept = Mux1H(startOH, windowExcept.dropRight(1))
    val endExcept = Mux1H(endOH, windowExcept)
    packet.except := FrontendExcept.safe(Mux(lowExcept.orR, lowExcept, endExcept))._1

    assembled.valid(lane)  := endOH.orR
    assembled.packet(lane) := packet
    if (lane + 1 < DecodeWidth) {
      // The next window starts one slot later, so its start uses the same bit index as this end.
      laneStartOH(lane + 1) := endOH
    }
  }

  assembled.popCount := PopCount(assembled.valid) +& PopCount(laneIs32)
  nextHeadPosition   := slotPosition(assembled.popCount)
}
