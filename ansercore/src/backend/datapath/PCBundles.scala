// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.datapath

import ansercore.backend.BackendParameters.ftqParameters

import ansercore.frontend.ftq.FTQPtr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

class PCAnchor(val params: BundleParams) extends Bundle {
  val ftqPtr    = new FTQPtr
  val ftqOffset = UInt(params.ftqOffsetWidth.W)
}

class PCTargetReadPort(val params: BundleParams = BundleParams()) extends Bundle {
  val valid     = Input(Bool())
  val ftqPtr    = Input(new FTQPtr)
  val ftqOffset = Input(UInt(params.ftqOffsetWidth.W))
  val pc        = Output(UInt(params.pcWidth.W))
}

class BJUPCReadPort(params: BundleParams) extends PCTargetReadPort(params) {
  val isRVC          = Input(Bool())
  val predictedTaken = Output(Bool())
  val predictedNext  = Output(UInt(params.pcWidth.W))
}

class RetirePCQuery(params: BundleParams) extends PCAnchor(params) {
  val robIdx    = UInt(params.robIndexWidth.W)
  val isRVC     = Bool()
  val successor = Bool()
}

/** Captured MRET/SRET destination; CSR owns it until the matching retirement query captures it. */
class XRETTarget(val params: BundleParams) extends Bundle {
  val robIdx = UInt(params.robIndexWidth.W)
  val target = UInt(params.pcWidth.W)
}

/** A target fault belongs to the instruction after the jump, after its link write retires. */
class FetchFaultTarget(params: BundleParams) extends XRETTarget(params) {
  val cause = UInt(6.W)
}
