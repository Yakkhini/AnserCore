package ansercore.backend.datapath

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.{AnsIssueUtils, AnsLoadWakeupPipePolicy, AnsWakeupFlush, AnsWakeupPipe}
import ansercore.backend.rename.AnsRenameRedirect
import ansercore.mem.{AnsLoadWakeup, AnsLsuResult}

/** LSU result-to-forward bridge and C3 check for a prior early load wakeup. */
class AnsLoadResultBridge(val params: BundleParams) extends Module {
  val io = IO(new Bundle {
    val flush   = Input(Valid(new AnsRenameRedirect(params)))
    val wakeup  = Input(Vec(params.loadPipelineWidth, Valid(new AnsLoadWakeup(params))))
    val cancel  = Input(Vec(params.loadPipelineWidth, new LoadCancel))
    val result  = Input(Vec(params.loadPipelineWidth, Valid(new AnsLsuResult(params))))
    val forward = Output(Vec(params.loadPipelineWidth, Valid(new ExuOutput(params, ExecutionUnitParams()))))
  })

  for (lane <- 0 until params.loadPipelineWidth) {
    val delay = Module(
      new AnsWakeupPipe(
        depth  = 3,
        gen    = new AnsLoadWakeup(params),
        policy = AnsLoadWakeupPipePolicy(),
        params = params,
      )
    )
    val flush = WireInit(0.U.asTypeOf(new AnsWakeupFlush(params)))
    flush.redirect     := io.flush
    delay.io.flush     := flush
    delay.io.enq.valid := io.wakeup(lane).valid
    delay.io.enq.bits  := io.wakeup(lane).bits

    val due     = delay.io.deq
    val result  = io.result(lane)
    val good    = result.valid && !result.bits.exceptionBits.orR && !result.bits.replayInst &&
      !AnsIssueUtils.needFlush(result.bits.robIdx, io.flush)
    val matches = result.bits.robIdx === due.bits.robIdx && result.bits.robUopIdx === due.bits.robUopIdx &&
      result.bits.pdest === due.bits.pdest && result.bits.intWen
    assert(!io.cancel(lane).first, "current LSU contract cancels only at C3/second")
    when(due.valid && !AnsIssueUtils.needFlush(due.bits.robIdx, io.flush)) {
      assert(io.cancel(lane).second || (good && matches), "load wakeup requires matching C3 result or second cancel")
      assert(!(io.cancel(lane).second && good && matches), "cancelled load attempt cannot write its predicted result")
    }

    val out = io.forward(lane)
    out.valid          := good
    out.bits           := 0.U.asTypeOf(out.bits)
    out.bits.data(0)   := result.bits.data
    out.bits.pdest     := result.bits.pdest
    out.bits.robIdx    := result.bits.robIdx
    out.bits.robUopIdx := result.bits.robUopIdx
    out.bits.intWen    := result.bits.intWen
    out.bits.fpWen     := result.bits.fpWen
    out.bits.fuType    := FuType.ldu.U
  }
}
