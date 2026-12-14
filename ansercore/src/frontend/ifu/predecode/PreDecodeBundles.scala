// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.predecode

import chisel3._
import chisel3.util._
import utils.Mux1H

import ansercore.frontend.ifu.IFUBundle
import ansercore.frontend.{CFIAttribute, CFIType, FetchBlock, FetchBlockEnd, RASAction}
import ansercore.frontend.bpu.ftb.FTBSlots
import ansercore.frontend.bpu.ftb.TailSlot

class PredecodeInfo extends IFUBundle {
  val redirectValid    = Bool()
  val end              = new FetchBlockEnd
  val isRVC            = Vec(FetchBlockNumSlots, Bool())
  val ftbAlias         = Bool()
  val decodeDirectTail = Valid(new TailSlot)
}

class PreDecodeCFIAttribute extends IFUBundle {
  val branch = Bool()
  val jal    = Bool()
  val jalr   = Bool()
  val call   = Bool()
  val ret    = Bool()

  def attribute: CFIAttribute = {
    val attr = Wire(new CFIAttribute)
    attr.cfiType   := Mux1H(
      Seq(
        branch -> CFIType.conditional,
        jal    -> CFIType.direct,
        jalr   -> CFIType.indirect,
      )
    )
    attr.rasAction := MuxCase(
      RASAction.none,
      Seq((call && ret) -> RASAction.pushAndPop, call -> RASAction.push, ret -> RASAction.pop),
    )
    attr
  }
}

class PreDecodeReq extends IFUBundle {
  val inst         = Vec(FetchBlockNumSlots, UInt(16.W))
  val fetchBlock   = new FetchBlock
  val ftbSlots     = new FTBSlots
  val hasException = Bool()
}
