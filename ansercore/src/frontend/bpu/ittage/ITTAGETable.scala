// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.ittage

import chisel3._
import chisel3.util._
import utils.Mux1H
import utils.SinglePortSRAMTemplate
import ansercore.frontend.bpu.tage.TAGETableInfo

class ITTAGETable(implicit info: TAGETableInfo) extends ITTAGEModule with ITTAGEHelper {
  class ITTAGETableIO extends ITTAGEBundle {
    val readReq       = Flipped(Valid(new ITTAGETableReadReq))
    val trainReadReq  = Flipped(Valid(new ITTAGETableReadReq))
    val trainWriteReq = Flipped(Valid(new ITTAGETableWriteReq))
    val readResp      = Output(new ITTAGETableResp)
    val trainReadResp = Output(new ITTAGETableResp)
    val resetDown     = Output(Bool())
  }

  val io = IO(new ITTAGETableIO)

  val predictReadReqValid = io.readReq.valid
  val predictReadReq      = io.readReq.bits
  val trainReadReqValid   = io.trainReadReq.valid
  val trainReadReq        = io.trainReadReq.bits
  val trainWriteReqValid  = io.trainWriteReq.valid
  val trainWriteReq       = io.trainWriteReq.bits

  val entrySram = Seq.tabulate(NumBanks, NumWays) { (_, _) =>
    Module(
      new SinglePortSRAMTemplate(
        gen         = new ITTAGEEntry,
        set         = NumSets,
        shouldReset = true,
        holdRead    = true,
      )
    )
  }

  // The caller arbitrates each bank with writes first, then training reads and finally prediction reads.
  (0 until NumBanks).foreach { bankIdx =>
    val trainWriteHit = bankSelected(trainWriteReqValid, trainWriteReq.bankMask, bankIdx)
    val trainRead     = bankSelected(trainReadReqValid, trainReadReq.bankMask, bankIdx)
    val predictRead   = bankSelected(predictReadReqValid, predictReadReq.bankMask, bankIdx)

    (0 until NumWays).foreach { wayIdx =>
      val entry      = entrySram(bankIdx)(wayIdx)
      val writeValid = if (NumWays == 1) trainWriteHit else trainWriteHit && trainWriteReq.wayOH.get(wayIdx)
      entry.io.en                    := writeValid || trainRead || predictRead
      entry.io.wen                   := writeValid
      entry.io.updateHeldOnWrite.get := false.B
      entry.io.addr                  := Mux1H(
        Seq(
          predictRead -> predictReadReq.setIdx,
          trainRead   -> trainReadReq.setIdx,
          writeValid  -> trainWriteReq.setIdx,
        )
      )
      entry.io.wdata                 := trainWriteReq.entry
    }
  }

  val readData = entrySram.map { bank =>
    bank.map(_.io.rdata)
  }

  assignBankRead(io.readResp.byWay, readData, predictReadReq.bankMask, predictReadReqValid)
  assignBankRead(io.trainReadResp.byWay, readData, trainReadReq.bankMask, trainReadReqValid)

  io.resetDown := entrySram(0)(0).io.resetDown.get
}
