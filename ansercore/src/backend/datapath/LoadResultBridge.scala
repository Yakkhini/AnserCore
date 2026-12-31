// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.datapath

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.{IssueUtils, LoadWakeupPipePolicy, WakeupFlush, WakeupPipe}
import ansercore.backend.rename.RenameRedirect
import ansercore.mem.{LoadWakeup, LsuResult}

/** LSU result-to-forward bridge and C3 check for a prior early load wakeup. */
class LoadResultBridge(val params: BundleParams) extends Module {
  val io = IO(new Bundle {
    val flush   = Input(Valid(new RenameRedirect(params)))
    val wakeup  = Input(Vec(params.loadPipelineWidth, Valid(new LoadWakeup(params))))
    val cancel  = Input(Vec(params.loadPipelineWidth, new LoadCancel))
    val result  = Input(Vec(params.loadPipelineWidth, Valid(new LsuResult(params))))
    val forward = Output(Vec(params.loadPipelineWidth, Valid(UInt(params.xlen.W))))
  })

  for (lane <- 0 until params.loadPipelineWidth) {
    val delay = Module(
      new WakeupPipe(
        depth  = 3,
        gen    = new LoadWakeup(params),
        policy = LoadWakeupPipePolicy(),
        params = params,
      )
    )
    val flush = WireInit(0.U.asTypeOf(new WakeupFlush(params)))
    flush.redirect     := io.flush
    delay.io.flush     := flush
    delay.io.enq.valid := io.wakeup(lane).valid
    delay.io.enq.bits  := io.wakeup(lane).bits

    val due     = delay.io.deq
    val result  = io.result(lane)
    val good    = result.valid && !result.bits.exceptionBits.orR && !result.bits.replayInst &&
      !IssueUtils.needFlush(result.bits.robIdx, io.flush)
    val matches = result.bits.robIdx === due.bits.robIdx && result.bits.robUopIdx === due.bits.robUopIdx &&
      result.bits.pdest === due.bits.pdest && result.bits.intWen
    assert(!io.cancel(lane).first, "current LSU contract cancels only at C3/second")
    when(due.valid && !IssueUtils.needFlush(due.bits.robIdx, io.flush)) {
      assert(io.cancel(lane).second || (good && matches), "load wakeup requires matching C3 result or second cancel")
      assert(!(io.cancel(lane).second && good && matches), "cancelled load attempt cannot write its predicted result")
    }

    val out = io.forward(lane)
    out.valid := good
    out.bits  := result.bits.data
  }
}
