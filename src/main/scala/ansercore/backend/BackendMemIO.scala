package ansercore.backend

import ansercore.backend.exu.{ExecKind, ExecRequest}
import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.dispatch.{LsqEnqOut, MemToDispatchBundle}
import ansercore.backend.issue.IssueParams
import ansercore.backend.rename.RenameRedirect
import ansercore.backend.rob.{RobLsqIO, RobParams, RobWbShape, RobWriteback}
import ansercore.mem._

/** Backend-to-LSU boundary. LSU-owned replay requests stay within the LSU. */
class BackendMemIO(val params: BundleParams) extends Bundle {
  val nonSpecRequest      = Flipped(Decoupled(new AnsNonSpecId(params)))
  val nonSpecDone         = Input(Valid(new AnsNonSpecId(params)))
  val maintenanceRequest  = Decoupled(new ExecRequest(params, ExecKind.fence))
  val maintenanceResponse = Flipped(Decoupled(new AnsMaintenanceResponse(params)))
  val request             =
    MixedVec(
      Seq(ExecKind.load, ExecKind.load, ExecKind.sta, ExecKind.std).map(k => Decoupled(new ExecRequest(params, k)))
    )
  val feedback            = Input(Vec(IssueParams.memFeedbackExus.size, new AnsMemFeedbackPorts(params)))
  val loadWakeup          = Input(Vec(params.loadPipelineWidth, Valid(new AnsLoadWakeup(params))))
  val loadCancel          = Input(Vec(params.loadPipelineWidth, new LoadCancel))
  val loadResult          = Input(Vec(params.loadPipelineWidth, Valid(new AnsLsuResult(params))))
  val completion          = Input(
    Vec(IssueParams.lsuCompletionWidth, Valid(new RobWriteback(params, RobWbShape.store)))
  )
  val flush               = Output(Valid(new RenameRedirect(params)))
  val lsqEnq              = Output(new LsqEnqOut(params))
  val release             = Input(new MemToDispatchBundle(params))
  val commit              = new RobLsqIO(RobParams.from(params))
}
