package ansercore.mem

import ansercore.backend.exu.{AnsExecKind, AnsExecRequest}
import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._
import ansercore.backend.issue.AnsIssueUtils
import ansercore.backend.rename.AnsRenameRedirect
import ansercore.backend.rob.{AnsRobWbShape, AnsRobWriteback}

/** Test script, not cache/TLB behavior. Values are supplied explicitly by the test. */
object LoadScenario {
  val hit         = 0
  val retryIq     = 1
  val queueReplay = 2
  val fastReplay  = 3
  val earlyRetry  = 4
  val fault       = 5
}

class LoadScript(val params: BundleParams) extends Bundle {
  val scenario    = UInt(3.W)
  val failures    = UInt(3.W)
  val data        = UInt(params.xlen.W)
  val earlyWakeup = Bool()
}

/** One active attempt and one replay holding slot per lane. No memory, address or cache model. */
class AnsLoadUnitStub(val params: BundleParams) extends Module {
  val io              = IO(new Bundle {
    val request      = Flipped(Decoupled(new AnsExecRequest(params, AnsExecKind.load)))
    val script       = Input(new LoadScript(params))
    val accept       = Input(Bool())
    val replayAccept = Input(Bool())
    val replayEnable = Input(Bool())
    val flush        = Input(Valid(new AnsRenameRedirect(params)))
    val feedback     = Output(new AnsMemFeedbackPorts(params))
    val wakeup       = Output(Valid(new AnsLoadWakeup(params)))
    val cancel       = Output(new LoadCancel)
    val result       = Output(Valid(new AnsLsuResult(params)))
    val replaying    = Output(Bool())
    val attempt      = Output(Valid(new AnsExecRequest(params, AnsExecKind.load)))
  })
  val active          = RegInit(false.B)
  val replay          = RegInit(false.B)
  val request         = Reg(chiselTypeOf(io.request.bits))
  val script          = Reg(new LoadScript(params))
  val age             = RegInit(0.U(2.W))
  val feedbackPending = RegInit(false.B)
  val predicted       = RegInit(false.B)
  val flushed         = (active || replay) && AnsIssueUtils.needFlush(request.robIdx, io.flush)
  val replayStart     = replay && !flushed && io.replayEnable
  io.request.ready := io.accept && !active && !replay
  val start          = io.request.fire && !AnsIssueUtils.needFlush(io.request.bits.robIdx, io.flush)
  val incoming       = Mux(replayStart, request, io.request.bits)
  val incomingScript = Mux(replayStart, script, io.script)
  val predict        = incoming.wen.get && incomingScript.earlyWakeup &&
    incomingScript.scenario =/= LoadScenario.earlyRetry.U

  io.attempt.valid         := start || replayStart
  io.attempt.bits          := incoming
  io.wakeup.valid          := io.attempt.valid && predict
  io.wakeup.bits.robIdx    := incoming.robIdx
  io.wakeup.bits.robUopIdx := incoming.robUopIdx
  io.wakeup.bits.pdest     := incoming.pdest.get
  io.replaying             := replay
  io.feedback              := 0.U.asTypeOf(io.feedback)
  io.cancel                := 0.U.asTypeOf(io.cancel)
  io.result                := 0.U.asTypeOf(io.result)

  def feedback(port: Valid[AnsMemIssueFeedback], release: Bool): Unit = {
    port.valid          := feedbackPending
    port.bits.robIdx    := request.robIdx
    port.bits.robUopIdx := request.robUopIdx
    port.bits.lqIdx     := request.lqIdx.get
    port.bits.sqIdx     := request.sqIdx.get
    port.bits.action    := Mux(release, AnsMemFeedbackAction.releaseIq, AnsMemFeedbackAction.retryIq)
  }

  when(start || replayStart) {
    active    := true.B
    replay    := false.B
    age       := 0.U
    predicted := predict
    when(start) {
      request         := io.request.bits
      script          := io.script
      feedbackPending := true.B
    }
  }.elsewhen(active && !flushed) {
    age := age + 1.U
    when(script.scenario === LoadScenario.earlyRetry.U) {
      feedback(io.feedback.early, false.B)
      active          := false.B
      feedbackPending := false.B
    }.elsewhen(age === 2.U) {
      active := false.B
      val failed     = script.failures =/= 0.U
      val queueRetry = script.scenario === LoadScenario.queueReplay.U && io.replayAccept
      val localRetry = script.scenario === LoadScenario.fastReplay.U
      val fault      = script.scenario === LoadScenario.fault.U
      when(failed || fault) {
        io.cancel.second := predicted
        when(failed && (queueRetry || localRetry)) {
          replay          := true.B
          script.failures := script.failures - 1.U
          when(queueRetry) {
            feedback(io.feedback.late, true.B)
            feedbackPending := false.B
          }
        }.elsewhen(!fault) {
          feedback(io.feedback.late, false.B)
          feedbackPending := false.B
        }
      }
      when(!failed || fault) {
        feedback(io.feedback.late, true.B)
        feedbackPending              := false.B
        io.result.valid              := true.B
        io.result.bits.robIdx        := request.robIdx
        io.result.bits.robUopIdx     := request.robUopIdx
        io.result.bits.pdest         := request.pdest.get
        io.result.bits.intWen        := request.wen.get
        io.result.bits.fpWen         := request.fpWen.get
        io.result.bits.data          := script.data
        io.result.bits.exceptionBits := Mux(fault, (BigInt(1) << ExceptionBits.loadAccessFault).U, 0.U)
      }
    }
  }
  when(flushed) {
    active          := false.B
    replay          := false.B
    feedbackPending := false.B
  }
}

/** Address retries do not resend already accepted store data. Each half completes independently. */
class AnsStoreUnitStub(val params: BundleParams) extends Module {
  val io = IO(new Bundle {
    val address       = Flipped(Decoupled(new AnsExecRequest(params, AnsExecKind.sta)))
    val data          = Flipped(Decoupled(new AnsExecRequest(params, AnsExecKind.std)))
    val acceptAddress = Input(Bool())
    val acceptData    = Input(Bool())
    val retryAddress  = Input(Bool())
    val flush         = Input(Valid(new AnsRenameRedirect(params)))
    val feedback      = Output(new AnsMemFeedbackPorts(params))
    val completion    = Output(Vec(2, Valid(new AnsRobWriteback(params, AnsRobWbShape.store))))
  })
  io.feedback := 0.U.asTypeOf(io.feedback)
  io.completion := 0.U.asTypeOf(io.completion)
  for ((in, half) <- Seq(io.address, io.data).zipWithIndex) {
    val valid   = RegInit(false.B)
    val bits    = Reg(chiselTypeOf(in.bits))
    val retry   = RegInit(false.B)
    val age     = RegInit(0.U(2.W))
    val flushed = valid && AnsIssueUtils.needFlush(bits.robIdx, io.flush)
    in.ready := !valid && (if (half == 0) io.acceptAddress else io.acceptData)
    when(in.fire && !AnsIssueUtils.needFlush(in.bits.robIdx, io.flush)) {
      valid := true.B
      bits  := in.bits
      retry := (if (half == 0) io.retryAddress else false.B)
      age   := 0.U
    }.elsewhen(valid && !flushed) {
      age := age + 1.U
      when(age === (if (half == 0) 1.U else 0.U)) {
        valid                                  := false.B
        if (half == 0) {
          val f = io.feedback.late
          f.valid          := true.B
          f.bits.robIdx    := bits.robIdx
          f.bits.robUopIdx := bits.robUopIdx
          f.bits.lqIdx     := bits.lqIdx.get
          f.bits.sqIdx     := bits.sqIdx.get
          f.bits.action    := Mux(retry, AnsMemFeedbackAction.retryIq, AnsMemFeedbackAction.releaseIq)
        }
        io.completion(half).valid              := !retry
        io.completion(half).bits.robIdx        := bits.robIdx
        io.completion(half).bits.robUopIdx     := bits.robUopIdx
        io.completion(half).bits.completionIdx := half.U
      }
    }
    when(flushed)(valid := false.B)
  }
}
