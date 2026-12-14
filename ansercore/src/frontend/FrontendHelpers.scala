// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend

import chisel3._
import chisel3.util._

trait FrontendHelper {
  this: HasFrontendParameters =>

  def sequentialEndOffset(startPC: UInt): UInt = {
    require(startPC.getWidth == PCWidth && FetchBlockNumSlots > 0)
    val lineSlotBits    = log2Ceil(CachelineBytes) - InstOffsetWidth
    val startSlotInLine = startPC(lineSlotBits - 1, 0)
    // In a power-of-two line, ~slot is the halfword distance to its last slot.
    val lineEndOffset   = ~startSlotInLine
    val maxBlockOffset  = (FetchBlockNumSlots - 1).U
    val endOffset       = Wire(UInt(FetchBlockOffsetWidth.W))
    endOffset := Mux(lineEndOffset < maxBlockOffset, lineEndOffset, maxBlockOffset)
    endOffset
  }

  def getVaddr(addr: UInt): UInt = {
    require(addr.getWidth > 0 && addr.getWidth <= vaddrWidth)
    val vaddr =
      if (addr.getWidth == vaddrWidth) addr
      else Cat(addr, 0.U((vaddrWidth - addr.getWidth).W))
    vaddr
  }

}
