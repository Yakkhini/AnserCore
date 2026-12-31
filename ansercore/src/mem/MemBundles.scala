// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

object MemFeedbackAction extends ChiselEnum {
  val retryIq, releaseIq = Value
}

/** Terminal feedback for one IQ attempt. releaseIq transfers ownership; it does not mean result readiness or ROB
  * completion.
  */
class MemIssueFeedback(val params: BundleParams) extends Bundle {
  val robIdx    = UInt(params.robIndexWidth.W)
  val robUopIdx = UInt(params.uop.uopIndexWidth.W)
  val lqIdx     = UInt(params.queueIndexWidth.W)
  val sqIdx     = UInt(params.queueIndexWidth.W)
  val action    = MemFeedbackAction()
}

/** The two producing stages may finish different requests together; each attempt terminates only once. */
class MemFeedbackPorts(val params: BundleParams) extends Bundle {
  val early                                   = Valid(new MemIssueFeedback(params))
  val late                                    = Valid(new MemIssueFeedback(params))
  def responses: Seq[Valid[MemIssueFeedback]] = Seq(early, late)
}

/** Notify in C0, broadcast in C1, and supply data or second cancellation in C3. FP loads use actual writeback only. */
class LoadWakeup(val params: BundleParams) extends Bundle {
  val robIdx    = UInt(params.robIndexWidth.W)
  val robUopIdx = UInt(params.uop.uopIndexWidth.W)
  val pdest     = UInt(params.physicalRegWidth.W)
}

/** Final LSU result payload consumed by Backend WBDataPath. */
class LsuResult(val params: BundleParams = BundleParams()) extends Bundle {
  val robUopIdx       = UInt(params.uop.uopIndexWidth.W)
  val mmio            = Bool()
  val robIdx          = UInt(params.robIndexWidth.W)
  val pdest           = UInt(params.physicalRegWidth.W)
  val value           = UInt(params.xlen.W)
  def data: UInt      = value
  def trapValue: UInt = value
  val intWen          = Bool()
  val fpWen           = Bool()
  val exceptionBits   = UInt(params.exceptionBits.W)
  val replayInst      = Bool()
}
