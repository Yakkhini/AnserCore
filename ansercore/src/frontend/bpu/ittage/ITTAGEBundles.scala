// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.ittage

import chisel3._
import chisel3.util._

import utils.SaturateCounter
import ansercore.frontend.bpu.tage.TAGETableInfo
import ansercore.frontend.FetchBlock
import ansercore.frontend.bpu.BPUTrain
import ansercore.frontend.bpu.phr.PHRAllFoldedHistories

class ITTAGEEntry(implicit info: TAGETableInfo) extends ITTAGEBundle {
  val ctr         = new SaturateCounter(ConfidenceCtrWidth)
  val tag         = UInt(TagWidth.W)
  val pointer     = UInt(RegionIdxWidth.W)
  val useful      = new SaturateCounter(UsefulCtrWidth)
  val offset      = UInt(TargetOffsetWidth.W)
  val usePCRegion = Bool()
}

class ITTAGETrain extends ITTAGEBundle {
  val startPC    = UInt(PCWidth.W)
  val target     = UInt(PCWidth.W)
  val phr        = new ITTAGEAllFoldedHistories
  val mispredict = Bool()
}

object ITTAGETrain {
  def fromCommit(commit: BPUTrain, trainPHR: PHRAllFoldedHistories): Valid[ITTAGETrain] = {
    val train = Wire(Valid(new ITTAGETrain))
    val end   = commit.fetchBlock.end
    train.valid           := end.cfiAttribute.needITTAGE &&
      (commit.mispredict || commit.meta.ittage.needUpdate)
    train.bits.startPC    := commit.fetchBlock.startPC
    train.bits.target     := commit.fetchBlock.end.target
    train.bits.phr        := ITTAGEAllFoldedHistories.fromPHR(trainPHR)
    train.bits.mispredict := commit.mispredict
    train
  }
}

class RegionEntry extends ITTAGEBundle {
  val valid  = Bool()
  val region = UInt(RegionWidth.W)
}

class ITTAGETableReadReq(implicit info: TAGETableInfo) extends ITTAGEBundle {
  val bankMask = UInt(NumBanks.W)
  val setIdx   = UInt(SetIdxWidth.W)
}

// Single-way writes replace the whole entry and carry over unmodified fields from the read response.
class ITTAGETableWriteReq(implicit info: TAGETableInfo) extends ITTAGEBundle {
  val bankMask = UInt(NumBanks.W)
  val setIdx   = UInt(SetIdxWidth.W)
  val wayOH    = if (NumWays == 1) None else Some(UInt(NumWays.W))
  val entry    = new ITTAGEEntry
}

// Expose a single entry for one way and a vector of entries for multiple ways.
class ITTAGETableResp(implicit info: TAGETableInfo) extends ITTAGEBundle {
  val entry   = if (NumWays == 1) Some(new ITTAGEEntry) else None
  val entries = if (NumWays > 1) Some(Vec(NumWays, new ITTAGEEntry)) else None

  def byWay: Seq[ITTAGEEntry] = if (NumWays == 1) Seq(entry.get) else entries.get.toSeq
}

class ITTAGEPredReq extends ITTAGEBundle {
  val startPC = UInt(PCWidth.W)
  val predPHR = new ITTAGEAllFoldedHistories
}

class ITTAGEPrediction extends ITTAGEBundle {
  val targetValid = Bool()
  val target      = UInt(PCWidth.W)
}

class ITTAGEMeta extends ITTAGEBundle {
  val needUpdate = Bool()
}

class ITTAGEFoldedHist(implicit info: TAGETableInfo) extends ITTAGEBundle {
  val forIdx: UInt      = UInt(SetIdxWidth.W)
  val forTag: Vec[UInt] = Vec(2, UInt(TagWidth.W))
}

class ITTAGEAllFoldedHistories extends ITTAGEBundle {
  val hist = MixedVec(TableInfos.map { implicit tableInfo =>
    new ITTAGEFoldedHist
  })
}

object ITTAGEAllFoldedHistories {
  def fromPHR(phr: PHRAllFoldedHistories): ITTAGEAllFoldedHistories = {
    val result = Wire(new ITTAGEAllFoldedHistories)
    result.TableInfos.zip(result.hist).foreach { case (info, hist) =>
      val folds = info.getTAGEFoldedHistoryInfo.map(phr.getHistWithInfo(_).foldedHist)
      hist.forIdx    := folds(0)
      hist.forTag(0) := folds(1)
      hist.forTag(1) := Cat(folds(2), 0.U(1.W))
    }
    result
  }
}
