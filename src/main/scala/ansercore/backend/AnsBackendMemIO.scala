package ansercore.backend

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.dispatch.{AnsLsqEnqOut, AnsMemToDispatchBundle}
import ansercore.backend.issue.AnsIssueParams
import ansercore.backend.rename.AnsRenameRedirect
import ansercore.backend.rob.{AnsRobLsqIO, AnsRobParams, AnsRobWriteback}
import ansercore.mem.{AnsLoadWakeup, AnsLsuResult, AnsMemFeedbackPorts}

/** Backend-to-LSU boundary. LSU-owned replay requests stay within the LSU. */
class AnsBackendMemIO(val params: BundleParams) extends Bundle {
  val request         =
    Vec(AnsIssueParams.memExus.size, Decoupled(new ExuInput(params, ExecutionUnitParams(numRegSrc = params.numSrc))))
  val feedback        = Input(Vec(AnsIssueParams.memFeedbackExus.size, new AnsMemFeedbackPorts(params)))
  val loadWakeup      = Input(Vec(params.loadPipelineWidth, Valid(new AnsLoadWakeup(params))))
  val loadCancel      = Input(Vec(params.loadPipelineWidth, new LoadCancel))
  val loadResult      = Input(Vec(params.loadPipelineWidth, Valid(new AnsLsuResult(params))))
  val storeCompletion = Input(Vec(AnsIssueParams.storeCompletionWidth, Valid(new AnsRobWriteback(params))))
  val flush           = Output(Valid(new AnsRenameRedirect(params)))
  val lsqEnq          = Output(new AnsLsqEnqOut(params))
  val release         = Input(new AnsMemToDispatchBundle(params))
  val commit          = new AnsRobLsqIO(AnsRobParams.from(params))
}
