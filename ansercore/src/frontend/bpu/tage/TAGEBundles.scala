// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.tage

import chisel3._
import chisel3.util._

import utils.SaturateCounter
import ansercore.frontend.bpu.phr.PHRAllFoldedHistories
import ansercore.frontend.bpu.BPUTrain

class TAGETableEntry(implicit info: TAGETableInfo) extends TAGEBundle {
  val ctr    = new SaturateCounter(TakenCtrWidth)
  val tag    = UInt(TagWidth.W)
  val useful = new SaturateCounter(UsefulCtrWidth)
}

class TAGETableReadReq(implicit info: TAGETableInfo) extends TAGEBundle {
  val bankMask = UInt(NumBanks.W)
  val setIdx   = UInt(SetIdxWidth.W)
}

class BaseTableReadReq extends TAGEBundle {
  val bankMask = UInt(NumBanks.W)
  val setIdx   = UInt(BaseTableSetIdxWidth.W)
}

class BaseTableWriteReq extends TAGEBundle {
  val bankMask = UInt(NumBanks.W)
  val setIdx   = UInt(BaseTableSetIdxWidth.W)
  val brMask   = UInt(NumBr.W)
  val entry    = Vec(NumBr, new SaturateCounter(BaseTakenCtrWidth))
}

class BaseTableResp extends TAGEBundle {
  val entries = Vec(NumBr, new SaturateCounter(BaseTakenCtrWidth))
}

class TAGETableWriteReq(implicit info: TAGETableInfo) extends TAGEBundle {
  val bankMask = UInt(NumBanks.W)
  val setIdx   = UInt(SetIdxWidth.W)
  val wayOH    = if (NumWays == 1) None else Some(UInt(NumWays.W))
  val entries  = Vec(NumWays, new TAGETableEntry)
}

class TAGETableResp(implicit info: TAGETableInfo) extends TAGEBundle {
  val entry   = if (NumWays == 1) Some(new TAGETableEntry) else None
  val entries = if (NumWays > 1) Some(Vec(NumWays, new TAGETableEntry)) else None

  def byWay: Seq[TAGETableEntry] = if (NumWays == 1) Seq(entry.get) else entries.get.toSeq
}

class TAGEMeta extends TAGEBundle {
  val providerValid       = Bool()
  val providerTableIdx    = UInt(TableIdxWidth.W)
  // Single-way metadata needs no way index.
  val providerTableWayIdx = if (NumWays > 1) Some(UInt(WayIdxWidth.W)) else None
  val providerCtr         = new SaturateCounter(TakenCtrWidth)
  val providerUseful      = new SaturateCounter(UsefulCtrWidth)
  val diff                =
    Bool() // The provider and alternate disagree. The base predictor supplies the alternate if no tagged alternate exists.
  val baseCtr        = new SaturateCounter(BaseTakenCtrWidth)
  val predictedTaken = Bool()

  def countersNeedUpdate(taken: Bool): Bool = {
    def canStep(ctr: SaturateCounter, increase: Bool): Bool =
      Mux(increase, !ctr.isSaturatePositive, !ctr.isSaturateNegative)

    val providerCorrect = providerCtr.isPositive === taken
    Mux(
      providerValid,
      canStep(providerCtr, taken) || (diff && canStep(providerUseful, providerCorrect)),
      canStep(baseCtr, taken),
    )
  }
}

class TAGEPredReq extends TAGEBundle {
  val pc      = UInt(PCWidth.W)
  val predPHR = new TAGEAllFoldedHistories
}

class TAGEFoldedHist(implicit info: TAGETableInfo) extends TAGEBundle {
  val forIdx: UInt      = UInt(SetIdxWidth.W)
  val forTag: Vec[UInt] = Vec(2, UInt(TagWidth.W))
}

class TAGEAllFoldedHistories extends TAGEBundle {
  val hist = MixedVec(TableInfos.map { implicit tableInfo =>
    new TAGEFoldedHist
  })
}

object TAGEAllFoldedHistories {
  def fromPHR(phr: PHRAllFoldedHistories): TAGEAllFoldedHistories = {
    val result = Wire(new TAGEAllFoldedHistories)
    result.TableInfos.zip(result.hist).foreach { case (info, hist) =>
      val folds = info.getTAGEFoldedHistoryInfo.map(phr.getHistWithInfo(_).foldedHist)
      hist.forIdx    := folds(0)
      hist.forTag(0) := folds(1)
      hist.forTag(1) := Cat(folds(2), 0.U(1.W))
    }
    result
  }
}

class TAGEBranchTrain extends TAGEBundle {
  val valid       = Bool()
  val offset      = UInt(FetchBlockOffsetWidth.W)
  val actualTaken = Bool()
  val mispredict  = Bool()
  val meta        = new TAGEMeta
}

class TAGETrain extends TAGEBundle {
  val startPC  = UInt(PCWidth.W)
  val phr      = new TAGEAllFoldedHistories
  val branches = Vec(NumBr, new TAGEBranchTrain)
}

object TAGETrain {
  def fromCommit(commit: BPUTrain, trainPHR: PHRAllFoldedHistories): Valid[TAGETrain] = {
    val train          = Wire(Valid(new TAGETrain))
    val fetchBlock     = commit.fetchBlock
    val fetchBlockEnd  = fetchBlock.end
    val predecodeSlots = commit.meta.ftb
    val tageMeta       = commit.meta.tage
    require(
      train.bits.branches.length == 2 && commit.meta.tage.length == 2,
      "TAGE training expects the FTB branch and tail slots",
    )

    train.bits.startPC := fetchBlock.startPC
    train.bits.phr     := TAGEAllFoldedHistories.fromPHR(trainPHR)
    val firstBranchOffset      = predecodeSlots.brSlot.offset
    val firstBranchAtEnd       = firstBranchOffset === fetchBlockEnd.endOffset
    val firstBranchWasExecuted = firstBranchOffset <= fetchBlockEnd.endOffset
    val firstBranchValid       = predecodeSlots.brSlot.valid && firstBranchWasExecuted
    val firstBranchIsBlockEnd  = predecodeSlots.brSlot.valid && firstBranchAtEnd

    train.bits.branches(0).valid       := firstBranchValid
    train.bits.branches(0).offset      := firstBranchOffset
    train.bits.branches(0).actualTaken := firstBranchAtEnd && fetchBlockEnd.taken
    train.bits.branches(0).meta        := tageMeta(0)
    train.bits.branches(0).mispredict  :=
      tageMeta(0).predictedTaken =/= (firstBranchAtEnd && fetchBlockEnd.taken)

    train.bits.branches(1).valid       := fetchBlockEnd.cfiAttribute.isConditional && !firstBranchIsBlockEnd
    train.bits.branches(1).offset      := fetchBlockEnd.endOffset
    train.bits.branches(1).actualTaken := fetchBlockEnd.taken
    train.bits.branches(1).meta        := tageMeta(1)
    train.bits.branches(1).mispredict  := tageMeta(1).predictedTaken =/= fetchBlockEnd.taken

    val needsUpdate = train.bits.branches
      .map { branch =>
        branch.valid && (branch.mispredict || branch.meta.countersNeedUpdate(branch.actualTaken))
      }
      .reduce(_ || _)
    train.valid := needsUpdate
    train
  }
}
