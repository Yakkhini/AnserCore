// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend

import chisel3._
import chisel3.util._

import ansercore.frontend.bpu._
import ansercore.frontend.ifu._
import ansercore.frontend.ftq._
import ansercore.frontend.ifu.predecode.PredecodeInfo
import ansercore.BackendRedirect

class BPUToFTQIO extends FrontendBundle {
  val s1FetchStartPC = Decoupled(UInt(PCWidth.W))
  val s3Update       = Valid(new PredictionUpdate)
}

class FTQToBPUIO extends FrontendBundle with HasFTQParameters {
  val redirect = Valid(new BPURedirect)
  val train    = Decoupled(new BPUTrain)
  val bpuPtr   = Output(new FTQPtr)
}

class FTQLookup extends FrontendBundle with HasFTQParameters {
  val lookupPC = UInt(PCWidth.W)
  val ftqPtr   = new FTQPtr
}

class FTQFetch extends FrontendBundle with HasFTQParameters {
  val startPC  = UInt(PCWidth.W)
  val ftqPtr   = new FTQPtr
  val parallel = Bool()
}

class FTQToIFUIO extends FrontendBundle with HasFTQParameters {
  val lookup             = Decoupled(new FTQLookup)
  val fetch              = Decoupled(new FTQFetch)
  val bpuOverride        = Valid(new FTQPtr)
  val predecodeQueryResp = Output(new IFUFetchPrediction)
}

class FTQPredecodeUpdate extends FrontendBundle {
  val startPC       = UInt(PCWidth.W)
  val preDecodeInfo = new PredecodeInfo
}

class IFUToFTQIO extends FrontendBundle with HasFTQParameters {
  // Selects the FTQ entry for both the prediction query and the update, including during a stall.
  val predecodePtr    = Output(new FTQPtr)
  val predecodeUpdate = Valid(new FTQPredecodeUpdate)
}

class FTQPredQueryResp extends FrontendBundle {
  val cfiPC  = UInt(PCWidth.W)
  val taken  = Bool()
  val target = UInt(PCWidth.W)
}

// Viewed from the requester. Each port returns the prediction combinationally.
class FTQPredQueryIO extends FrontendBundle {
  val req  = Output(new FTQPosition)
  val resp = Input(new FTQPredQueryResp)
}

class BackendFTQIO extends FrontendBundle {
  val commit    = Valid(new FTQPosition)
  val redirect  = Valid(new BackendRedirect)
  val predQuery = Vec(NumPredQueryPorts, new FTQPredQueryIO)
}

class FetchBlockEnd extends FrontendBundle {
  val endOffset    = UInt(FetchBlockOffsetWidth.W)
  val taken        = Bool()
  val cfiAttribute = new CFIAttribute
  val target       = UInt(PCWidth.W) // Branch target when taken.
}

class FetchBlock extends FrontendBundle {
  val startPC = UInt(PCWidth.W)
  val end     = new FetchBlockEnd

  def fallThroughPC: UInt =
    (startPC + end.endOffset + 1.U)(PCWidth - 1, 0)

  def nextPC: UInt =
    Mux(end.taken, end.target, fallThroughPC)
}

/* *** public const & type *** */
class CFIAttribute extends Bundle {
  val cfiType   = CFIType()
  val rasAction = RASAction()

  def isNone: Bool           = CFIType.isNone(cfiType)
  def isConditional: Bool    = CFIType.isConditional(cfiType)
  def isDirect: Bool         = CFIType.isDirect(cfiType)
  def isIndirect: Bool       = CFIType.isIndirect(cfiType)
  def hasUnconditional: Bool = CFIType.hasUnconditional(cfiType)

  def hasPop: Bool  = RASAction.hasPop(rasAction)
  def hasPush: Bool = RASAction.hasPush(rasAction)

  def needITTAGE: Bool = CFIType.isIndirect(cfiType)
}

object CFIAttribute {
  def none: CFIAttribute = {
    val attr = Wire(new CFIAttribute)
    attr.cfiType   := CFIType.none
    attr.rasAction := RASAction.none
    attr
  }
}

object RASAction extends ChiselEnum {
  val none, pop, push, pushAndPop = Value

  def hasPop(action:  Type): Bool = action === pop || action === pushAndPop
  def hasPush(action: Type): Bool = action === push || action === pushAndPop
}

object CFIType extends ChiselEnum {
  val none, conditional, direct, indirect = Value

  def isNone(cfiType:        Type): Bool = cfiType === none
  def isConditional(cfiType: Type): Bool = cfiType === conditional
  def isDirect(cfiType:      Type): Bool = cfiType === direct
  def isIndirect(cfiType:    Type): Bool = cfiType === indirect

  def hasUnconditional(cfiType: Type): Bool = cfiType === direct || cfiType === indirect
}

object FrontendExcept extends ChiselEnum {
  val none, pageFault, accessFault = Value

  def hasException(e: Type): Bool =
    e =/= none

  def isException(e: Type): Bool = hasException(e)
}
