// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.ftb

import chisel3._
import chisel3.util._
import utils.Mux1H
import ansercore.frontend.{CFIType, FetchBlock, RASAction}

trait FTBHelper {
  this: HasFTBParameters =>

  def getBankMask(pc: UInt): UInt = {
    require(pc.getWidth == PCWidth)
    val mask = if (NumBanks == 1) {
      1.U(1.W)
    } else {
      UIntToOH(getBankIndex(pc), NumBanks)
    }
    require(mask.getWidth == NumBanks)
    mask
  }

  def getBankIndex(pc: UInt): UInt = {
    require(pc.getWidth == PCWidth)
    require(NumBanks > 1, "1 bank has no bank index")
    val bank = pc(BankIdxWidth - 1, 0)
    require(bank.getWidth == BankIdxWidth)
    bank
  }

  def bankSelected(valid: Bool, bankMask: UInt, bankIdx: Int): Bool =
    if (NumBanks == 1) valid else valid && bankMask(bankIdx)

  // Connect a single bank directly. For multiple banks, register the mask to select the response.
  def assignBankRead[T <: Data](
    dest:      scala.collection.Seq[T],
    bankData:  scala.collection.Seq[scala.collection.Seq[T]],
    bankMask:  UInt,
    readValid: Bool,
  ): Unit = {
    if (NumBanks == 1) {
      dest.zipWithIndex.foreach { case (entry, idx) =>
        entry := bankData.head(idx)
      }
    } else {
      val readBank = RegEnable(bankMask, readValid)
      dest.zipWithIndex.foreach { case (entry, idx) =>
        entry := Mux1H((0 until NumBanks).map { bankIdx =>
          readBank(bankIdx) -> bankData(bankIdx)(idx)
        })
      }
    }
  }

  def getSetIndex(pc: UInt): UInt = {
    require(pc.getWidth == PCWidth)
    pc(BankIdxWidth + SetIdxWidth - 1, BankIdxWidth)
  }

  def getTag(pc: UInt): UInt = {
    require(pc.getWidth == PCWidth)
    pc(SetIdxWidth + BankIdxWidth + TagWidth - 1, SetIdxWidth + BankIdxWidth)
  }

  // Insert the committed exit in offset order, replacing a matching offset. Stop at an unconditional jump or a second branch.
  def insertSlot(meta: FTBSlots, fetchBlock: FetchBlock): FTBSlots = {
    val end         = fetchBlock.end
    val status      = TargetStatus.fromBlock(fetchBlock)
    val oldBr       = meta.brSlot
    val oldTail     = meta.tailSlot
    val conditional = end.cfiAttribute.isConditional

    val newBrSlot = Wire(new BranchSlot)
    newBrSlot.valid   := conditional
    newBrSlot.offset  := end.endOffset
    newBrSlot.lower   := end.target(11, 0)
    newBrSlot.tarStat := status

    val newTailSlot = Wire(new TailSlot)
    newTailSlot.cfiAttribute := end.cfiAttribute
    newTailSlot.offset       := end.endOffset
    newTailSlot.lower        := Mux(conditional, end.target(11, 0), end.target(19, 0))
    newTailSlot.tarStat      := status

    val oldBrAsTail = Wire(new TailSlot)
    oldBrAsTail.cfiAttribute.cfiType   := CFIType.conditional
    oldBrAsTail.cfiAttribute.rasAction := RASAction.none
    oldBrAsTail.offset                 := oldBr.offset
    oldBrAsTail.lower                  := oldBr.lower
    oldBrAsTail.tarStat                := oldBr.tarStat

    val useNewBr     = conditional && (!oldBr.valid || end.endOffset <= oldBr.offset)
    val useNewTail   = end.cfiAttribute.hasUnconditional || (oldBr.valid && end.endOffset > oldBr.offset)
    val moveBrToTail = conditional && oldBr.valid && end.endOffset < oldBr.offset
    val result       = WireDefault(meta)

    when(useNewBr) {
      result.brSlot := newBrSlot
    }

    when(moveBrToTail || useNewTail) {
      result.tailSlot := Mux(moveBrToTail, oldBrAsTail, newTailSlot)
    }
    result
  }

  def getTarget(pc: UInt, tarStat: TargetStatus.Type, lower: UInt): UInt = {
    require(pc.getWidth == PCWidth)
    val lowerWidth = lower.getWidth

    val pcHigh = pc(PCWidth - 1, lowerWidth)
    Cat(TargetStatus.targetHigh(tarStat, pcHigh), lower)
  }

}
