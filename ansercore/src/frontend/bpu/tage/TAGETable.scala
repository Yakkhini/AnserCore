// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.tage

import chisel3._
import chisel3.experimental.BundleLiterals._
import chisel3.util._
import utils.Mux1H
import utils.SinglePortSRAMTemplate
import utils.SaturateCounter

class TAGETable(implicit info: TAGETableInfo) extends TAGEModule with TAGEHelper {
  class TAGETableIO extends TAGEBundle {
    val readReq       = Flipped(Valid(new TAGETableReadReq))
    val trainReadReq  = Flipped(Valid(new TAGETableReadReq))
    val trainWriteReq = Flipped(Valid(new TAGETableWriteReq))
    val readResp      = Output(new TAGETableResp)
    val trainReadResp = Output(new TAGETableResp)
    val resetDown     = Output(Bool())
  }

  val io = IO(new TAGETableIO)

  val predictReadReqValid = io.readReq.valid
  val predictReadReq      = io.readReq.bits
  val trainReadReqValid   = io.trainReadReq.valid
  val trainReadReq        = io.trainReadReq.bits
  val trainWriteReqValid  = io.trainWriteReq.valid
  val trainWriteReq       = io.trainWriteReq.bits

  val resetEntry = (new TAGETableEntry).Lit(
    _.ctr.value    -> SaturateCounter.WeakPositive(TakenCtrWidth).U(TakenCtrWidth.W),
    _.tag          -> 0.U(TagWidth.W),
    _.useful.value -> 0.U(UsefulCtrWidth.W),
  )

  val entrySram = Seq.tabulate(NumBanks, NumWays) { (_, _) =>
    Module(
      new SinglePortSRAMTemplate(
        gen         = new TAGETableEntry,
        set         = NumSets,
        shouldReset = true,
        holdRead    = true,
        resetValue  = Some(resetEntry),
      )
    )
  }

  // The caller schedules accesses by bank, giving writes priority over training reads and training reads over prediction.
  (0 until NumBanks).foreach { bankIdx =>
    val trainWriteHit  = bankSelected(trainWriteReqValid, trainWriteReq.bankMask, bankIdx)
    val trainReadHit   = bankSelected(trainReadReqValid, trainReadReq.bankMask, bankIdx)
    val predictReadHit = bankSelected(predictReadReqValid, predictReadReq.bankMask, bankIdx)
    assert(!(trainWriteHit && trainReadHit), "tage train write and train read hit one bank")
    assert(!((trainWriteHit || trainReadHit) && predictReadHit), "tage train and predict hit one bank")

    (0 until NumWays).foreach { wayIdx =>
      val entry    = entrySram(bankIdx)(wayIdx)
      val writeWay = if (NumWays == 1) trainWriteHit else trainWriteHit && trainWriteReq.wayOH.get(wayIdx)
      entry.io.en                    := writeWay || trainReadHit || predictReadHit
      entry.io.wen                   := writeWay
      entry.io.updateHeldOnWrite.get := false.B
      entry.io.addr                  := utils.Mux1H(
        Seq(
          predictReadHit -> predictReadReq.setIdx,
          trainReadHit   -> trainReadReq.setIdx,
          writeWay       -> trainWriteReq.setIdx,
        )
      )
      entry.io.wdata                 := trainWriteReq.entries(wayIdx)
    }
  }

  val readData = entrySram.map { bank =>
    bank.map(_.io.rdata)
  }

  assignBankRead(io.readResp.byWay, readData, predictReadReq.bankMask, predictReadReqValid)
  assignBankRead(io.trainReadResp.byWay, readData, trainReadReq.bankMask, trainReadReqValid)

  io.resetDown := entrySram(0)(0).io.resetDown.get
}

class TAGEBase extends TAGEModule with TAGEHelper {
  class TAGEBaseIO extends TAGEBundle {
    val readReq       = Flipped(Valid(new BaseTableReadReq))
    val trainReadReq  = Flipped(Valid(new BaseTableReadReq))
    val trainWriteReq = Flipped(Valid(new BaseTableWriteReq))
    val readResp      = Output(new BaseTableResp)
    val trainReadResp = Output(new BaseTableResp)
    val resetDown     = Output(Bool())
  }

  val io = IO(new TAGEBaseIO)

  val predictReadReqValid = io.readReq.valid
  val predictReadReq      = io.readReq.bits
  val trainReadReqValid   = io.trainReadReq.valid
  val trainReadReq        = io.trainReadReq.bits
  val trainWriteReqValid  = io.trainWriteReq.valid
  val trainWriteReq       = io.trainWriteReq.bits

  val baseSram = Seq.tabulate(NumBanks, NumBr) { (_, _) =>
    Module(
      new SinglePortSRAMTemplate(
        gen         = new SaturateCounter(BaseTakenCtrWidth),
        set         = BaseTableSets,
        shouldReset = true,
        holdRead    = true,
      )
    )
  }

  (0 until NumBanks).foreach { bankIdx =>
    val trainWriteHit  = bankSelected(trainWriteReqValid, trainWriteReq.bankMask, bankIdx)
    val trainReadHit   = bankSelected(trainReadReqValid, trainReadReq.bankMask, bankIdx)
    val predictReadHit = bankSelected(predictReadReqValid, predictReadReq.bankMask, bankIdx)
    assert(!(trainWriteHit && trainReadHit), "tage base write and train read hit one bank")
    assert(!((trainWriteHit || trainReadHit) && predictReadHit), "tage base train and predict hit one bank")

    (0 until NumBr).foreach { brIdx =>
      val base    = baseSram(bankIdx)(brIdx)
      val writeBr = trainWriteHit && trainWriteReq.brMask(brIdx)
      base.io.en                    := writeBr || trainReadHit || predictReadHit
      base.io.wen                   := writeBr
      base.io.updateHeldOnWrite.get := false.B
      base.io.addr                  := utils.Mux1H(
        Seq(
          predictReadHit -> predictReadReq.setIdx,
          trainReadHit   -> trainReadReq.setIdx,
          writeBr        -> trainWriteReq.setIdx,
        )
      )
      base.io.wdata                 := trainWriteReq.entry(brIdx)
    }
  }

  val readData = baseSram.map { bank =>
    bank.map(_.io.rdata)
  }
  assignBankRead(io.readResp.entries, readData, predictReadReq.bankMask, predictReadReqValid)
  assignBankRead(io.trainReadResp.entries, readData, trainReadReq.bankMask, trainReadReqValid)
  io.resetDown := baseSram(0)(0).io.resetDown.get
}
