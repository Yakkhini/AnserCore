// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend

import ansercore.BackendRedirect
import ansercore.backend.Bundles.{BundleParams, RegisterWriteBundle}
import ansercore.backend.exu.csr.TrapRequest
import ansercore.backend.issue.IssueParams
import ansercore.backend.rename.RabCommitIO
import ansercore.backend.rob.RobParams
import chisel3._
import chisel3.util.{log2Ceil, Valid}

/** Optional passive events. No observer can stall or modify the backend. */
class BackendSimProbe(val params: BundleParams) extends Bundle {
  val intWrites     = Vec(IssueParams.nIntWb, new RegisterWriteBundle(params.physicalRegWidth, params.xlen))
  val rab           = new RabCommitIO(params)
  val rabPending    = UInt(RobParams.from(params).rabPtrWidth.W)
  val retiredDests  = UInt((params.uop.archDestCountWidth + log2Ceil(params.commitWidth)).W)
  val trap          = Valid(new TrapRequest(params))
  val pendingPtr    = UInt(params.robIndexWidth.W)
  val retirePcValid = Bool()
  val retirePc      = UInt(params.pcWidth.W)
  val redirect      = Valid(new BackendRedirect)
  val fenceI        = Bool()
}

/** Test-only recovery observations. This interface is absent from the system simulator. */
class BackendRecoveryProbe(val params: BundleParams) extends Bundle {
  val branchAccepted = Bool()
  val restore        = Bool()
  val restoreDone    = Bool()
  val exuFire        = Vec(
    IssueParams.nExu,
    Valid(new Bundle {
      val robIdx    = UInt(params.robIndexWidth.W)
      val robUopIdx = UInt(params.uop.uopIndexWidth.W)
    }),
  )
  val rab            = new RabCommitIO(params)
  val rabPending     = UInt(RobParams.from(params).rabPtrWidth.W)
}
