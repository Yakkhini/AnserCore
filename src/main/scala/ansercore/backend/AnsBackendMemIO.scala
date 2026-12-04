package ansercore.backend

import ansercore.backend.exu.{AnsExecKind, AnsExecRequest}
import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.dispatch.{AnsLsqEnqOut, AnsMemToDispatchBundle}
import ansercore.backend.issue.AnsIssueParams
import ansercore.backend.rename.AnsRenameRedirect
import ansercore.backend.rob.{AnsRobLsqIO, AnsRobParams, AnsRobWbShape, AnsRobWriteback}
import ansercore.mem._

/** Backend-to-LSU boundary. LSU-owned replay requests stay within the LSU. */
class AnsBackendMemIO(val params: BundleParams) extends Bundle {
  val nonSpecRequest      = Flipped(Decoupled(new AnsNonSpecId(params)))
  val nonSpecDone         = Input(Valid(new AnsNonSpecId(params)))
  val maintenanceRequest  = Decoupled(new AnsExecRequest(params, AnsExecKind.fence))
  val maintenanceResponse = Flipped(Decoupled(new AnsMaintenanceResponse(params)))
  val request             =
    MixedVec(
      Seq(AnsExecKind.load, AnsExecKind.load, AnsExecKind.sta, AnsExecKind.std).map(k =>
        Decoupled(new AnsExecRequest(params, k))
      )
    )
  val feedback            = Input(Vec(AnsIssueParams.memFeedbackExus.size, new AnsMemFeedbackPorts(params)))
  val loadWakeup          = Input(Vec(params.loadPipelineWidth, Valid(new AnsLoadWakeup(params))))
  val loadCancel          = Input(Vec(params.loadPipelineWidth, new LoadCancel))
  val loadResult          = Input(Vec(params.loadPipelineWidth, Valid(new AnsLsuResult(params))))
  val completion          = Input(
    Vec(AnsIssueParams.lsuCompletionWidth, Valid(new AnsRobWriteback(params, AnsRobWbShape.store)))
  )
  val flush               = Output(Valid(new AnsRenameRedirect(params)))
  val lsqEnq              = Output(new AnsLsqEnqOut(params))
  val release             = Input(new AnsMemToDispatchBundle(params))
  val commit              = new AnsRobLsqIO(AnsRobParams.from(params))
}
