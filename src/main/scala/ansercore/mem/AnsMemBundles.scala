package ansercore.mem

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

object AnsMemFeedbackAction extends ChiselEnum {
  val retryIq, releaseIq = Value
}

/** Terminal feedback for one IQ attempt. releaseIq transfers ownership; it does not mean result readiness or ROB
  * completion.
  */
class AnsMemIssueFeedback(val params: BundleParams) extends Bundle {
  val robIdx    = UInt(params.robIndexWidth.W)
  val robUopIdx = UInt(params.uop.uopIndexWidth.W)
  val lqIdx     = UInt(params.queueIndexWidth.W)
  val sqIdx     = UInt(params.queueIndexWidth.W)
  val action    = AnsMemFeedbackAction()
}

/** The two producing stages may finish different requests together; each attempt terminates only once. */
class AnsMemFeedbackPorts(val params: BundleParams) extends Bundle {
  val early                                      = Valid(new AnsMemIssueFeedback(params))
  val late                                       = Valid(new AnsMemIssueFeedback(params))
  def responses: Seq[Valid[AnsMemIssueFeedback]] = Seq(early, late)
}

/** Notify in C0, broadcast in C1, and supply data or second cancellation in C3. FP loads use actual writeback only. */
class AnsLoadWakeup(val params: BundleParams) extends Bundle {
  val robIdx    = UInt(params.robIndexWidth.W)
  val robUopIdx = UInt(params.uop.uopIndexWidth.W)
  val pdest     = UInt(params.physicalRegWidth.W)
}

/** Final LSU result payload consumed by Backend WbDataPath. */
class AnsLsuResult(val params: BundleParams = BundleParams()) extends Bundle {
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
