// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu

import chisel3._
import ansercore.frontend.{FetchBlockEnd, FrontendExcept}
import ansercore.frontend.ftq.FTQPtr
import ansercore.frontend.bpu.ftb.FTBSlots

class IFUFetchPrediction extends IFUBundle {
  val end      = new FetchBlockEnd
  val ftbSlots = new FTBSlots
}

class IFUPrediction extends IFUBundle {
  val taken      = Bool()
  val target     = UInt(PCWidth.W)
  val rasTopAddr = UInt(PCWidth.W)
  val endOffset  = UInt(FetchBlockOffsetWidth.W)
}

class FetchPipeResp extends IFUBundle {
  val ftqPtr  = new FTQPtr
  val startPC = UInt(PCWidth.W)
  val inst    = Vec(FetchBlockNumSlots, UInt((MinInstBytes * 8).W))
  val except  = FrontendExcept()
}
