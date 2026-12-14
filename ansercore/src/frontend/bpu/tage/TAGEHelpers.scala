// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.tage

import chisel3._
import chisel3.util._
import utils.{HighPriorityOH, Mux1H, SaturateCounter, XorFold}

trait TAGEHelper extends HasTAGEParameters {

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

  def getSetIndex(pc: UInt, hist: TAGEFoldedHist)(implicit info: TAGETableInfo): UInt = {
    require(pc.getWidth == PCWidth && hist.forIdx.getWidth == SetIdxWidth)
    val pcSet = pc(BankPCLow + SetIdxWidth - 1, BankPCLow)
    XorFold(Cat(pcSet, hist.forIdx), SetIdxWidth)
  }

  protected def getBaseTags(pc: UInt, phr: TAGEAllFoldedHistories): Seq[UInt] = {
    require(pc.getWidth == PCWidth)
    TableInfos.zip(phr.hist).map { case (info, hist) =>
      val tagLo = BankPCLow + SetIdxWidth(info)
      val width = TagWidth(info)
      val pcTag = pc(tagLo + width - 1, tagLo)
      XorFold(Cat(pcTag, hist.forTag(0), hist.forTag(1)), width)
    }
  }

  protected def getTags(baseTags: Seq[UInt], offset: UInt): Seq[UInt] =
    baseTags.map { baseTag =>
      require(offset.getWidth <= baseTag.getWidth)
      baseTag ^ offset
    }

  def getBaseSetIndex(pc: UInt): UInt = {
    val pcSet = pc(BaseTableSetIdxWidth + BankPCLow - 1, BankPCLow)
    require(pcSet.getWidth == BaseTableSetIdxWidth)
    pcSet
  }

  final protected class ResolvedTables(
    val wayHits:       Seq[UInt],
    val providerOH:    UInt,
    val providerEntry: TAGETableEntry,
    val altOH:         UInt,
    val altEntry:      TAGETableEntry,
  ) {
    def providerValid: Bool = providerOH.orR
    def altValid: Bool      = altOH.orR

    def alternateTaken(baseCtr: SaturateCounter): Bool =
      Mux(altValid, altEntry.ctr.isPositive, baseCtr.isPositive)

    def toMeta(baseCtr: SaturateCounter, predictedTaken: Bool): TAGEMeta = {
      val meta = Wire(new TAGEMeta)
      meta.providerValid    := providerValid
      meta.providerTableIdx := OHToUInt(providerOH)
      if (NumWays > 1) {
        meta.providerTableWayIdx.get := OHToUInt(Mux1H(providerOH, wayHits))
      }
      meta.providerCtr      := providerEntry.ctr
      meta.providerUseful   := providerEntry.useful
      meta.baseCtr          := baseCtr
      meta.diff             := providerValid && (providerEntry.ctr.isPositive =/= alternateTaken(baseCtr))
      meta.predictedTaken   := predictedTaken
      meta
    }
  }

  protected def resolveTables(responses: Seq[TAGETableResp], tags: Seq[UInt]): ResolvedTables = {
    require(responses.size == NumTables && tags.size == NumTables)
    val wayHits      = responses.zip(tags).map { case (response, tag) =>
      VecInit(response.byWay.map(_.tag === tag)).asUInt
    }
    val tableEntries = responses.zip(wayHits).map { case (response, hits) =>
      if (NumWays == 1) response.byWay.head else Mux1H(hits, response.byWay)
    }
    val tableHits    = VecInit(wayHits.map(_.orR)).asUInt
    val providerOH   = HighPriorityOH(tableHits)
    val altOH        = HighPriorityOH(tableHits & ~providerOH)
    new ResolvedTables(
      wayHits       = wayHits,
      providerOH    = providerOH,
      providerEntry = Mux1H(providerOH, tableEntries),
      altOH         = altOH,
      altEntry      = Mux1H(altOH, tableEntries),
    )
  }
}
