// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.phr

import chisel3._
import chisel3.util._

import ansercore.frontend.FetchBlock
import utils.{QueuePtr, XorFold}

class PHRPtr(chunks: Int) extends QueuePtr[PHRPtr](chunks)

class PHRCheckpoint extends PHRBundle {
  val nextWritePtr   = new PHRPtr(RingChunks)
  val savedLowChunks = Vec(RemainChunks, UInt(Shamt.W))
}

class PHRPath extends PHRBundle {
  val startPC = UInt(PCWidth.W)
  val target  = UInt(PCWidth.W)

  def hash: UInt = {
    require(HashWidth < PCWidth)
    // Both addresses are in halfwords. Skip the low bit of each halfword address as well.
    startPC(HashWidth, 1) ^ target(HashWidth, 1)
  }
}

object PHRPath {
  def fromFetchBlock(block: FetchBlock): PHRPath = {
    val path = Wire(new PHRPath)
    path.startPC := block.startPC
    path.target  := block.end.target
    path
  }
}

class PHRRecovery extends PHRBundle {
  val checkpoint = new PHRCheckpoint
  val taken      = Bool()
  val path       = new PHRPath
}

object PHRRecovery {
  def apply(checkpoint: PHRCheckpoint, block: FetchBlock): PHRRecovery = {
    val recovery = Wire(new PHRRecovery)
    recovery.checkpoint := checkpoint
    recovery.taken      := block.end.taken
    recovery.path       := PHRPath.fromFetchBlock(block)
    recovery
  }
}

class PHRFoldedHistory(implicit info: FoldedHistoryInfo) extends PHRBundle {
  val foldInfo   = info
  val foldedHist = UInt(info.FoldedLength.W)

  def foldFromPHR(logicalPHR: UInt): UInt = {
    require(logicalPHR.getWidth == MaxHistoryBits)
    require(info.FoldedLength <= MaxHistoryBits)
    require(info.HistoryLength <= MaxHistoryBits)
    XorFold(logicalPHR, inWidth = info.HistoryLength, outWidth = info.FoldedLength)
  }

  def updateFolded(evictedBits: UInt, pathHashBits: UInt): UInt = {
    val historyLen      = info.HistoryLength
    val foldedWidth     = info.FoldedLength
    val evictedBitCount = math.min(Shamt, historyLen)
    require(evictedBits.getWidth == evictedBitCount)
    require(pathHashBits.getWidth == HashWidth)

    // Rotate the old fold, then XOR out the rotated contribution of the bits leaving this table's history window.
    val evictedFoldOffset = (historyLen - evictedBitCount + Shamt) % foldedWidth
    val foldedEvictedBits = XorFold(evictedBits, foldedWidth).rotateLeft(evictedFoldOffset)
    val foldedPathHash    = XorFold(pathHashBits, inWidth = math.min(historyLen, HashWidth), outWidth = foldedWidth)
    foldedHist.rotateLeft(Shamt % foldedWidth) ^ foldedEvictedBits ^ foldedPathHash
  }
}

class PHRAllFoldedHistories extends PHRBundle {
  val allHist = MixedVec(AllFoldedHistoryInfo.toSeq.sortBy(_.asTuple).map { implicit info =>
    new PHRFoldedHistory
  })

  def getHistWithInfo(info: FoldedHistoryInfo): PHRFoldedHistory = {
    val selected = allHist.filter(_.foldInfo == info)
    require(selected.length == 1)
    selected.head
  }

  def foldFromPHR(logicalPHR: UInt): PHRAllFoldedHistories = {
    val result = Wire(new PHRAllFoldedHistories)
    result.allHist.foreach { hist =>
      hist.foldedHist := hist.foldFromPHR(logicalPHR)
    }
    result
  }

  def updateFolded(logicalPHR: UInt, pathHashBits: UInt): PHRAllFoldedHistories = {
    require(logicalPHR.getWidth == MaxHistoryBits)
    val result = Wire(new PHRAllFoldedHistories)
    for ((currentFold, nextFold) <- allHist.zip(result.allHist)) {
      val historyLen  = currentFold.foldInfo.HistoryLength
      val evictedBits = logicalPHR(historyLen - 1, math.max(0, historyLen - Shamt))
      nextFold.foldedHist := currentFold.updateFolded(evictedBits, pathHashBits)
    }
    result
  }
}
