// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._
import ansercore.backend.issue.{IssueParams, IssueUtils}
import ansercore.backend.rename.RenameRedirect

/** One completion per cycle. DIV wins after reset; only a successful transfer rotates priority. A stalled selection
  * stays locked until accepted or cancelled by redirect.
  */
class UncertainCompletionArbiter(val params: BundleParams = BundleParams()) extends Module {
  private val n = IssueParams.nUncertainGroups
  require(n == 2, "scalar completion arbitration supports exactly DIV and CSR/FENCE")
  val io        = IO(new Bundle {
    val flush = Input(Valid(new RenameRedirect(params)))
    val in    = Vec(n, Flipped(Decoupled(new ExecResult(params, "control"))))
    val out   = Decoupled(new ExecResult(params, "control"))
  })
  val preferCSR = RegInit(false.B)
  val locked    = RegInit(false.B)
  val lockedCSR = RegInit(false.B)
  val live      = VecInit(io.in.map(in => in.valid && !IssueUtils.needFlush(in.bits.robIdx, io.flush)))
  val lockLive  = locked && live(lockedCSR)
  val chooseCSR = Mux(lockLive, lockedCSR, live(1) && (preferCSR || !live(0)))
  io.out.valid                        := live(chooseCSR)
  io.out.bits                         := io.in(chooseCSR).bits
  for (i <- 0 until n) io.in(i).ready := io.out.ready && io.out.valid && chooseCSR === (i == 1).B
  when(io.out.fire) {
    preferCSR := !chooseCSR
    locked    := false.B
  }.elsewhen(io.out.valid) {
    locked    := true.B
    lockedCSR := chooseCSR
  }.otherwise {
    locked := false.B
  }
}
