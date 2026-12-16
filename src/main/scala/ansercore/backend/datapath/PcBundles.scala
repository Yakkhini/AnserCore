package ansercore.backend.datapath

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

class PcAnchor(val params: BundleParams) extends Bundle {
  val ftqPtr    = new FtqPtr(params)
  val ftqOffset = UInt(params.ftqOffsetWidth.W)
}

/** Published before any instruction in the block can enter the backend. */
class FtqBlock(params: BundleParams) extends Bundle {
  val ftqPtr          = new FtqPtr(params)
  val base            = UInt(params.pcWidth.W)
  val endOffset       = UInt(params.ftqOffsetWidth.W)
  val endIsRvc        = Bool()
  val endTaken        = Bool()
  val predictedNextPc = UInt(params.pcWidth.W)
  val fetchFaultOnly  = Bool()
}

class PcTargetReadPort(val params: BundleParams = BundleParams()) extends Bundle {
  val valid     = Input(Bool())
  val ftqPtr    = Input(new FtqPtr(params))
  val ftqOffset = Input(UInt(params.ftqOffsetWidth.W))
  val pc        = Output(UInt(params.pcWidth.W))
}

class BjuPcReadPort(params: BundleParams) extends PcTargetReadPort(params) {
  val isRvc          = Input(Bool())
  val predictedTaken = Output(Bool())
  val predictedNext  = Output(UInt(params.pcWidth.W))
}

class RetirePcQuery(params: BundleParams) extends PcAnchor(params) {
  val robIdx    = UInt(params.robIndexWidth.W)
  val isRvc     = Bool()
  val successor = Bool()
}

/** Captured MRET/SRET destination; CSR owns it until the matching retirement query captures it. */
class XretTarget(val params: BundleParams) extends Bundle {
  val robIdx = UInt(params.robIndexWidth.W)
  val target = UInt(params.pcWidth.W)
}
