// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.uftb

import chisel3._
import chisel3.util._

import utils.Mux1H
import utils.SaturateCounter
import ansercore.frontend.{CFIAttribute, CFIType, FetchBlockEnd, FrontendHelper, RASAction}
import ansercore.frontend.bpu.ftb.FTBEntry

class UFTB extends UFTBModule with UFTBHelper with FrontendHelper {
  class UFTBIO extends UFTBBundle {
    val s1PC       = Input(UInt(PCWidth.W))
    val prediction = Output(new FetchBlockEnd)
  }
  val io = IO(new UFTBIO)
  val predictPC = io.s1PC

//------------------------predirect-------------------------//
  val uftb   = RegInit(VecInit(Seq.fill(NumWays)(0.U.asTypeOf(new FTBEntry))))
  val ctr    = RegInit(
    VecInit.fill(NumWays)(
      VecInit.fill(NumBr)(
        SaturateCounter(CtrWidth, 0)
      )
    )
  )
  val pcTag  = getTag(predictPC)
  val wayHit = uftb.map { entry =>
    entry.tag === pcTag
  }

  val hitBrSlot   = Mux1H(wayHit, uftb.map(_.brSlot))
  val hitTailSlot = Mux1H(wayHit, uftb.map(_.tailSlot))
  val hitCtr      = Mux1H(wayHit, ctr)
  val branchCtr   = hitCtr(0)
  val tailCtr     = hitCtr(1)
  val brHit       = hitBrSlot.valid
  val tailHit     = !hitTailSlot.cfiAttribute.isNone

  val sequentialOffset = sequentialEndOffset(predictPC)

  val branchTarget     = getTarget(predictPC, hitBrSlot.tarStat, hitBrSlot.lower)
  val tailCondTarget   = getTarget(predictPC, hitTailSlot.tarStat, hitTailSlot.lower(11, 0))
  val tailDirectTarget = getTarget(predictPC, hitTailSlot.tarStat, hitTailSlot.lower)
  val tailTarget       = Mux(hitTailSlot.cfiAttribute.isConditional, tailCondTarget, tailDirectTarget)

  val branchSlotTaken = brHit && branchCtr.isPositive
  val tailSlotTaken   =
    hitTailSlot.cfiAttribute.hasUnconditional || hitTailSlot.cfiAttribute.isConditional && tailCtr.isPositive

  val taken     = branchSlotTaken || tailSlotTaken
  val endOffset = Mux(branchSlotTaken, hitBrSlot.offset, Mux(tailHit, hitTailSlot.offset, sequentialOffset))
  val target    = Mux(branchSlotTaken, branchTarget, tailTarget)

  // Connect
  val branchAttribute = Wire(new CFIAttribute)
  branchAttribute.cfiType   := CFIType.conditional
  branchAttribute.rasAction := RASAction.none

  val prediction = Wire(new FetchBlockEnd)
  prediction.taken        := taken
  prediction.endOffset    := endOffset
  prediction.cfiAttribute := Mux(branchSlotTaken, branchAttribute, hitTailSlot.cfiAttribute)
  prediction.target       := target

  // Output
  io.prediction := prediction
}
