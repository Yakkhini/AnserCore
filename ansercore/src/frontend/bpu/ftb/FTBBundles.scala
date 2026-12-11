// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.ftb

import chisel3._
import chisel3.util._
import ansercore.frontend.{CFIAttribute, FetchBlock}
import ansercore.frontend.bpu.BPUTrain

object TargetStatus extends ChiselEnum {
  val sameHigh   = Value(0.U)
  val plusOne    = Value(1.U)
  val minusOne   = Value(2.U)
  val outOfRange = Value(3.U)

  def fromTarget(pc: UInt, target: UInt, lowerWidth: Int): Type = {
    require(pc.getWidth == target.getWidth && pc.getWidth - lowerWidth >= 2)
    val base  = pc(pc.getWidth - 1, lowerWidth)
    val high  = target(target.getWidth - 1, lowerWidth)
    val same  = high === base
    val plus  = high === (base + 1.U)
    val minus = high === (base - 1.U)
    utils.Mux1H(
      Seq(
        same                     -> sameHigh,
        plus                     -> plusOne,
        minus                    -> minusOne,
        !(same || plus || minus) -> outOfRange,
      )
    )
  }

  def targetHigh(status: Type, pcHigh: UInt): UInt =
    MuxLookup(status, pcHigh)(
      Seq(
        plusOne  -> (pcHigh + 1.U),
        minusOne -> (pcHigh - 1.U),
      )
    )

  def fromBlock(block: FetchBlock): Type = Mux(
    block.end.cfiAttribute.isConditional,
    fromTarget(block.startPC, block.end.target, 12),
    fromTarget(block.startPC, block.end.target, 20),
  )
}

class BranchSlot extends FTBBundle {
  val valid   = Bool()
  val offset  = UInt(FetchBlockOffsetWidth.W)
  val lower   = UInt(12.W)
  val tarStat = TargetStatus()
}

class TailSlot extends FTBBundle {
  val cfiAttribute = new CFIAttribute
  val offset       = UInt(FetchBlockOffsetWidth.W)
  val lower        = UInt(20.W)
  val tarStat      = TargetStatus()

  def valid: Bool = !cfiAttribute.isNone
}

class FTBEntry extends FTBBundle {
  val tag      = UInt(TagWidth.W)
  val brSlot   = new BranchSlot
  val tailSlot = new TailSlot

  def occupied: Bool = brSlot.valid || !tailSlot.cfiAttribute.isNone
}

class FTBPredReq extends FTBBundle {
  val pc = UInt(PCWidth.W)
}

class FTBPrediction extends FTBBundle {
  val branchValid       = Bool()
  val tailCFIAttribute  = new CFIAttribute
  val branchTarget      = UInt(PCWidth.W)
  val tailTarget        = UInt(PCWidth.W)
  val fallThroughOffset = UInt(FetchBlockOffsetWidth.W) // End of the sequential window when the tail is empty.
  val branchOffset      = UInt(FetchBlockOffsetWidth.W)
  val tailOffset        = UInt(FetchBlockOffsetWidth.W) // Original tail slot offset passed to TAGE.
}

// A valid slot identifies a CFI in the block. An earlier taken branch can skip it.
class FTBSlots extends FTBBundle {
  val brSlot   = new BranchSlot
  val tailSlot = new TailSlot
}

class FTBTrain extends FTBBundle {
  val fetchBlock = new FetchBlock
  val meta       = new FTBSlots
}

object FTBTrain {
  def fromCommit(commit: BPUTrain): Valid[FTBTrain] = {
    val train       = Wire(Valid(new FTBTrain))
    val block       = commit.fetchBlock
    val end         = block.end
    val meta        = commit.meta.ftb
    val br          = meta.brSlot
    val tail        = meta.tailSlot
    val status      = TargetStatus.fromBlock(block)
    val brMatches   = br.valid && br.offset === end.endOffset &&
      br.lower === end.target(11, 0) && br.tarStat === status
    val tailMatches = tail.cfiAttribute.asUInt === end.cfiAttribute.asUInt &&
      tail.offset === end.endOffset && tail.lower(11, 0) === end.target(11, 0) && tail.tarStat === status

    val insertBranch = end.cfiAttribute.isConditional && !brMatches && !tailMatches
    val needsUpdate  = end.taken && commit.mispredict && (insertBranch || end.cfiAttribute.hasUnconditional)

    train.valid           := needsUpdate
    train.bits.fetchBlock := block
    train.bits.meta       := meta
    train
  }
}

class FTBReadReq extends FTBBundle {
  val bankMask = UInt(NumBanks.W)
  val setIdx   = UInt(SetIdxWidth.W)
}

class FTBWriteReq extends FTBBundle {
  val bankMask = UInt(NumBanks.W)
  val setIdx   = UInt(SetIdxWidth.W)
  val wayOH    = if (NumWays == 1) None else Some(UInt(NumWays.W))
  val entry    = new FTBEntry
}

// A single way needs no way vector.
class FTBStorageResp extends FTBBundle {
  val entry   = if (NumWays == 1) Some(new FTBEntry) else None
  val entries = if (NumWays > 1) Some(Vec(NumWays, new FTBEntry)) else None

  def byWay: Seq[FTBEntry] = if (NumWays == 1) Seq(entry.get) else entries.get.toSeq
}
