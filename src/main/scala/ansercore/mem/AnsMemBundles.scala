package ansercore.mem

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

object AnsMemFeedbackAction extends ChiselEnum {
  val retryIq, releaseIq = Value
}

/** 一次 IQ 尝试的终结反馈。releaseIq 是责任转移，不是结果就绪或 ROB 完成。 */
class AnsMemIssueFeedback(val params: BundleParams) extends Bundle {
  val robIdx    = UInt(params.robIndexWidth.W)
  val robUopIdx = UInt(params.uop.uopIndexWidth.W)
  val lqIdx     = UInt(params.queueIndexWidth.W)
  val sqIdx     = UInt(params.queueIndexWidth.W)
  val action    = AnsMemFeedbackAction()
}

/** 两个产生阶段可同时结束不同请求；同一尝试只能结束一次。 */
class AnsMemFeedbackPorts(val params: BundleParams) extends Bundle {
  val early                                      = Valid(new AnsMemIssueFeedback(params))
  val late                                       = Valid(new AnsMemIssueFeedback(params))
  def responses: Seq[Valid[AnsMemIssueFeedback]] = Seq(early, late)
}

/** C0 通知，C1 广播，C3 必须供数或 second 取消。浮点 load 只走实际 WB。 */
class AnsLoadWakeup(val params: BundleParams) extends Bundle {
  val robIdx    = UInt(params.robIndexWidth.W)
  val robUopIdx = UInt(params.uop.uopIndexWidth.W)
  val pdest     = UInt(params.physicalRegWidth.W)
}

/** LSU 最终结果的接口 payload；写回由 Backend 的 WbDataPath 消费。 */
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
