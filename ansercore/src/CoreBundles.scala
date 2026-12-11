// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore

import chisel3._
import chisel3.util._
import ansercore.frontend.ftq.FTQPosition
import ansercore.frontend.ifu.ibuffer.InstPacket
import ansercore.mmu.l1Tlb.{ITLBResp, ITlbReq, TLBAccessIO}
import ansercore.mmu.pmp.PMPQueryIO
import ansercore.mmu.pma.PMAQueryIO
import ansercore.frontend.FTQPredQueryIO

class BackendFrontendIO extends AnserBundle {
  val fencei    = Output(Bool())
  val commit    = Valid(new FTQPosition)
  val redirect  = Valid(new BackendRedirect)
  val predQuery = Vec(NumPredQueryPorts, new FTQPredQueryIO)
  val fromIFU   = Flipped(Vec(DecodeWidth, Decoupled(new InstPacket)))
}

class FrontendMMUIO extends AnserBundle {
  val itlb = new TLBAccessIO(new ITlbReq, new ITLBResp)
  val pmp  = new PMPQueryIO
  val pma  = new PMAQueryIO
}

// FrontEnd <=> BackEnd
class BackendRedirect extends AnserBundle {
  val redirectPosition = new FTQPosition
  val target           = UInt(PCWidth.W)
  val fetchAction      = BackendFetchAction()
  val mispredict       = Bool()

  def actualTaken: Bool = mispredict && (fetchAction === BackendFetchAction.useTarget)
}

object BackendFetchAction extends ChiselEnum {
  val replayInst, nextInst, useTarget, waitForResume = Value
}
