package ansercore.mem

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scala.collection.mutable.ArrayBuffer
import ansercore.backend.{AnsBackend, AnsBackendDebugIO}
import ansercore.backend.Bundles._
import ansercore.backend.issue.{AnsIssueParams, IssueTestUtils}

/** Exercises the public LSU interface, including the actual Dispatch BusyTable and MemScheduler. */
class AnsMemBackendHarness extends Module {
  val p       = BundleParams()
  val io      = IO(new Bundle {
    val ftqPublish    = Flipped(Decoupled(new ansercore.backend.datapath.AnsFtqBlock(p)))
    val ftqRestartPtr = Output(Valid(new FtqPtr(p)))
    val redirect      = Output(Valid(new ansercore.backend.rob.AnsRobFlushInfo(p)))
    val in            = Vec(p.renameWidth, Flipped(Decoupled(new StaticInst(p))))
    val script        = Input(Vec(p.loadPipelineWidth, new LoadScript(p)))
    val storeRetry    = Input(Bool())
    val storeData     = Output(Valid(UInt(p.xlen.W)))
    val feedback      = Output(new AnsMemFeedbackPorts(p))
    val attempts      = Output(Vec(p.loadPipelineWidth, Bool()))
    val debug         = Output(new AnsBackendDebugIO(p))
  })
  val backend = Module(new AnsBackend(p))
  backend.io.platform                      := 0.U.asTypeOf(backend.io.platform)
  backend.io.bootPc                        := 0.U.asTypeOf(backend.io.bootPc)
  backend.io.mem.nonSpecRequest.valid      := false.B
  backend.io.mem.nonSpecRequest.bits       := 0.U.asTypeOf(backend.io.mem.nonSpecRequest.bits)
  backend.io.mem.nonSpecDone               := 0.U.asTypeOf(backend.io.mem.nonSpecDone)
  backend.io.mem.maintenanceRequest.ready  := false.B
  backend.io.mem.maintenanceResponse.valid := false.B
  backend.io.mem.maintenanceResponse.bits  := 0.U.asTypeOf(backend.io.mem.maintenanceResponse.bits)
  backend.io.ftqPublish                    <> io.ftqPublish
  io.ftqRestartPtr                         := backend.io.ftqRestartPtr
  io.redirect                              := backend.io.frontendRedirect
  backend.io.in                            <> io.in
  io.debug                                 := backend.io.debug
  val mem   = backend.io.mem
  val loads = Seq.fill(p.loadPipelineWidth)(Module(new AnsLoadUnitStub(p)))
  for ((load, lane) <- loads.zipWithIndex) {
    load.io.request      <> mem.request(lane)
    load.io.script       := io.script(lane)
    load.io.accept       := true.B
    load.io.replayAccept := true.B
    load.io.replayEnable := true.B
    load.io.flush        := mem.flush
    mem.feedback(lane)   := load.io.feedback
    mem.loadWakeup(lane) := load.io.wakeup
    mem.loadCancel(lane) := load.io.cancel
    mem.loadResult(lane) := load.io.result
    io.attempts(lane)    := load.io.attempt.valid
  }
  val store = Module(new AnsStoreUnitStub(p))
  store.io.address       <> mem.request(2)
  store.io.data          <> mem.request(3)
  store.io.flush         := mem.flush
  store.io.acceptAddress := true.B
  store.io.acceptData    := true.B
  store.io.retryAddress  := io.storeRetry
  mem.feedback(2)        := store.io.feedback
  mem.completion         := store.io.completion
  io.feedback            := store.io.feedback
  io.storeData.valid     := store.io.data.fire
  io.storeData.bits      := store.io.data.bits.storeData.get
  // Only resource accounting is modeled. This test does not emulate an LSQ or memory.
  mem.release            := 0.U.asTypeOf(mem.release)
  mem.release.lcommit    := mem.commit.lcommit
  mem.release.scommit    := mem.commit.scommit
  mem.commit.mmioBusy    := false.B
}

class AnsMemBackendSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "Backend LSU boundary"
  it should "retire a replayed load and its dependent store through real Dispatch and Scheduler wiring" in {
    test(new AnsMemBackendHarness).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      val ftq          =
        new ansercore.backend.FtqTestDriver(d.io.ftqPublish, d.io.ftqRestartPtr, d.io.redirect, d.clock, d.io.in)
      d.io.in.foreach { in => in.valid.poke(false.B); IssueTestUtils.zero(in.bits) }
      IssueTestUtils.zero(d.io.script); d.io.storeRetry.poke(true.B)
      for (script <- d.io.script) {
        script.scenario.poke(LoadScenario.queueReplay.U); script.failures.poke(1.U)
        script.data.poke(42.U); script.earlyWakeup.poke(true.B)
      }
      d.reset.poke(true.B); ftq.step(2); d.reset.poke(false.B); ftq.step(5)
      // ld x1, 0(x0); addi x2, x1, 7; sd x2, 0(x0).
      val instructions = Seq(BigInt("00003083", 16), BigInt("00708113", 16), BigInt("00203023", 16))
      for ((instr, lane) <- instructions.zipWithIndex) {
        val in = d.io.in(lane)
        in.valid.poke(true.B); in.bits.instr.poke(instr.U);
        ftq.anchor(in.bits, 0x1000 + lane * 4)
      }
      d.io.in(0).ready.expect(true.B); ftq.step(); d.io.in.foreach(_.valid.poke(false.B))
      val data         = ArrayBuffer.empty[BigInt]
      var attempts     = 0
      var feedbacks    = 0
      var retired      = 0
      for (_ <- 0 until 100) {
        attempts += d.io.attempts.count(_.peek().litToBoolean)
        if (d.io.storeData.valid.peek().litToBoolean) data += d.io.storeData.bits.peek().litValue
        if (d.io.feedback.late.valid.peek().litToBoolean) {
          feedbacks += 1
          d.io.storeRetry.poke(false.B)
        }
        for (
          (valid, info) <- d.io.debug.robCommits.commitValid.zip(d.io.debug.robCommits.info)
          if valid.peek().litToBoolean
        ) retired += info.retireCount.peek().litValue.toInt
        ftq.step()
      }
      attempts shouldBe 2
      feedbacks shouldBe 2
      data.toSeq shouldBe Seq(BigInt(49))
      retired shouldBe 3
    }
  }
}
