// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.ibuffer

import chisel3._
import chisel3.util._

import ansercore.frontend.ftq.FTQPtr
import ansercore.frontend.FrontendExcept

class IBufferEntry extends IBufferBundle {
  val slot               = UInt(16.W)
  val instEnd            = Bool()
  val isLastInFetchBlock = Bool()
}

class IBufferExceptionEntry extends IBufferBundle {
  val except  = FrontendExcept()
  val bankPtr = UInt(NumWriteBanks.W)
  val rowPtr  = UInt(WriteBankDepth.W)
}

class InstPacket extends IBufferBundle {
  // For a 16-bit instruction, only inst(15, 0) is meaningful.
  val inst               = UInt(32.W)
  val isLastInFetchBlock = Bool()
  val ftqPtr             = new FTQPtr
  val endOffset          = UInt(FetchBlockOffsetWidth.W)
  val except             = FrontendExcept()
}

class IBufferReq extends IBufferBundle {
  val ftqPtr         = new FTQPtr
  val slots          = Vec(FetchBlockNumSlots, UInt(16.W))
  val slotInstEnd    = Vec(FetchBlockNumSlots, Bool()) // Marks the last halfword of an instruction.
  val lastSlotOffset = UInt(FetchBlockOffsetWidth.W)   // Offset of the last slot in the fetch block.
  val except         = FrontendExcept()
}
