// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend

import ansercore.backend.exu.{ExecKind, ExecRequest}
import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.dispatch.{LSQEnqOut, MemToDispatchBundle}
import ansercore.backend.issue.IssueParams
import ansercore.backend.rename.RenameRedirect
import ansercore.backend.rob.{ROBLSQIO, ROBParams, ROBWBShape, ROBWriteback}
import ansercore.mem._

/** Backend-to-LSU boundary. LSU-owned replay requests stay within the LSU. */
class BackendMemIO(val params: BundleParams) extends Bundle {
  val nonSpecRequest      = Flipped(Decoupled(new NonSpecId(params)))
  val nonSpecDone         = Input(Valid(new NonSpecId(params)))
  val maintenanceRequest  = Decoupled(new ExecRequest(params, ExecKind.Fence))
  val maintenanceResponse = Flipped(Decoupled(new MaintenanceResponse(params)))
  val request             =
    MixedVec(
      Seq(ExecKind.Load, ExecKind.Load, ExecKind.STA, ExecKind.STD).map(k => Decoupled(new ExecRequest(params, k)))
    )
  val feedback            = Input(Vec(IssueParams.memFeedbackEXUs.size, new MemFeedbackPorts(params)))
  val loadWakeup          = Input(Vec(params.loadPipelineWidth, Valid(new LoadWakeup(params))))
  val loadCancel          = Input(Vec(params.loadPipelineWidth, new LoadCancel))
  val loadResult          = Input(Vec(params.loadPipelineWidth, Valid(new LsuResult(params))))
  val completion          = Input(
    Vec(IssueParams.lsuCompletionWidth, Valid(new ROBWriteback(params, ROBWBShape.Store)))
  )
  val flush               = Output(Valid(new RenameRedirect(params)))
  val lsqEnq              = Output(new LSQEnqOut(params))
  val release             = Input(new MemToDispatchBundle(params))
  val commit              = new ROBLSQIO(ROBParams.from(params))
}
