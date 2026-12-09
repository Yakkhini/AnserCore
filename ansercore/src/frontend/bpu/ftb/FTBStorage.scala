// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.ftb

import chisel3._
import chisel3.util._
import utils.Mux1H
import utils.SinglePortSRAMTemplate

class FTBStorage extends FTBModule with FTBHelper {
  class FTBStorageIO extends FTBBundle {
    val predictReadReq  = Flipped(Valid(new FTBReadReq))
    val trainReadReq    = Flipped(Valid(new FTBReadReq))
    val trainWriteReq   = Flipped(Valid(new FTBWriteReq))
    val predictReadResp = Output(new FTBStorageResp)
    val trainReadResp   = Output(new FTBStorageResp)
    val resetDown       = Output(Bool())
  }

  val io = IO(new FTBStorageIO)

  val s0PredictReadValid = io.predictReadReq.valid
  val s0PredictReadReq   = io.predictReadReq.bits
  val s0TrainReadValid   = io.trainReadReq.valid
  val s0TrainReadReq     = io.trainReadReq.bits
  val s2TrainWriteValid  = io.trainWriteReq.valid
  val s2TrainWriteReq    = io.trainWriteReq.bits

  val entrySram = Seq.tabulate(NumBanks, NumWays) { (_, _) =>
    Module(
      new SinglePortSRAMTemplate(
        gen         = new FTBEntry,
        set         = NumSets,
        shouldReset = true,
        holdRead    = true,
      )
    )
  }

  // FTB arbitration selects one operation per bank each cycle. Different banks can operate concurrently.
  (0 until NumBanks).foreach { bankIdx =>
    val s2TrainWriteBank  = bankSelected(s2TrainWriteValid, s2TrainWriteReq.bankMask, bankIdx)
    val s0TrainReadBank   = bankSelected(s0TrainReadValid, s0TrainReadReq.bankMask, bankIdx)
    val s0PredictReadBank = bankSelected(s0PredictReadValid, s0PredictReadReq.bankMask, bankIdx)

    val setIdx = Mux1H(
      Seq(
        s2TrainWriteBank  -> s2TrainWriteReq.setIdx,
        s0TrainReadBank   -> s0TrainReadReq.setIdx,
        s0PredictReadBank -> s0PredictReadReq.setIdx,
      )
    )

    (0 until NumWays).foreach { wayIdx =>
      val entry           = entrySram(bankIdx)(wayIdx)
      val s2TrainWriteWay =
        if (NumWays == 1) s2TrainWriteBank else s2TrainWriteBank && s2TrainWriteReq.wayOH.get(wayIdx)
      entry.io.en                    := s2TrainWriteWay || s0TrainReadBank || s0PredictReadBank
      entry.io.wen                   := s2TrainWriteWay
      entry.io.updateHeldOnWrite.get := false.B
      entry.io.addr                  := setIdx
      entry.io.wdata                 := s2TrainWriteReq.entry
    }
  }

  // Use the bank mask captured with the request to select the synchronous read response.
  val readData = entrySram.map { bank =>
    bank.map(_.io.rdata)
  }

  if (NumWays == 1) {
    val s1ReadEntries = readData.map(bank => Seq(bank.head))
    assignBankRead(Seq(io.predictReadResp.entry.get), s1ReadEntries, s0PredictReadReq.bankMask, s0PredictReadValid)
    assignBankRead(Seq(io.trainReadResp.entry.get), s1ReadEntries, s0TrainReadReq.bankMask, s0TrainReadValid)
  } else {
    assignBankRead(io.predictReadResp.entries.get, readData, s0PredictReadReq.bankMask, s0PredictReadValid)
    assignBankRead(io.trainReadResp.entries.get, readData, s0TrainReadReq.bankMask, s0TrainReadValid)
  }

  io.resetDown := entrySram(0)(0).io.resetDown.get
}
