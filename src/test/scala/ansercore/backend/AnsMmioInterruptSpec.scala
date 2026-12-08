package ansercore.backend

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.Bundles._
import ansercore.backend.exu.csr.AnsTrapRequest
import ansercore.backend.issue.{AnsIssueParams, AnsStoreAddress, AnsStoreData, IssueTestUtils}
import ansercore.backend.rob.AnsRobFlushInfo
import ansercore.mem.AnsMemFeedbackAction

/** Observation only: the production CSR/ROB/WB connections are unchanged. */
private class AnsInterruptObservedBackend(allowTerminalFault: Boolean = false) extends AnsBackend() {
  val observe = IO(new Bundle {
    val trap             = Output(Valid(new AnsTrapRequest(params)))
    val trapFire         = Output(Bool())
    val interrupt        = Output(Bool())
    val memoryWritebacks = Output(UInt(3.W))
    val loadWrites       = Output(UInt(3.W))
  })
  observe.trap.valid := csr.io.trapRequest.valid
  observe.trap.bits := csr.io.trapRequest.bits
  observe.trapFire  := csr.io.trapRequest.fire
  observe.interrupt := csr.io.interrupt.valid
  val memoryWb = wbDp.io.toRob.drop(AnsIssueParams.lsuResultCompletionBase)
  observe.memoryWritebacks := PopCount(memoryWb.map(_.valid))
  observe.loadWrites       := PopCount(
    wbDp.io.toIntRf
      .slice(AnsIssueParams.lsuIntWbBase, AnsIssueParams.lsuIntWbBase + params.loadPipelineWidth)
      .map(_.wen)
  )
  memoryWb.foreach(w =>
    when(w.valid) {
      assert(!w.bits.replayInst, "MMIO must complete without replay")
      if (!allowTerminalFault) assert(!w.bits.exceptionBits.orR, "unexpected MMIO exception")
    }
  )
}

/** One device transaction, with independently controlled permission and terminal response. All memory instructions use
  * the device model; no speculative wakeup or fabricated completion.
  */
private class AnsMmioInterruptHarness(faultFirstTransaction: Boolean = false) extends Module {
  val p       = BundleParams()
  val io      = IO(new Bundle {
    val ftqPublish         = Flipped(Decoupled(new ansercore.backend.datapath.AnsFtqBlock(p)))
    val ftqRestartPtr      = Output(Valid(new FtqPtr(p)))
    val in                 = Vec(p.renameWidth, Flipped(Decoupled(new StaticInst(p))))
    val mtip               = Input(Bool())
    val allowGrant         = Input(Bool())
    val finish             = Input(Bool())
    val debug              = Output(new AnsBackendDebugIO(p))
    val redirect           = Output(Valid(new AnsRobFlushInfo(p)))
    val trap               = Output(Valid(new AnsTrapRequest(p)))
    val trapFire           = Output(Bool())
    val interrupt          = Output(Bool())
    val requestPending     = Output(Bool())
    val nonSpecRequest     = Output(Bool())
    val granted            = Output(Bool())
    val addressAttempts    = Output(UInt(8.W))
    val dataAttempts       = Output(UInt(8.W))
    val deviceTransactions = Output(UInt(8.W))
    val terminalResponses  = Output(UInt(8.W))
    val writebacks         = Output(UInt(8.W))
    val loadWrites         = Output(UInt(8.W))
    val retiredMemory      = Output(UInt(8.W))
    val storeValue         = Output(UInt(p.xlen.W))
  })
  val backend = Module(new AnsInterruptObservedBackend(allowTerminalFault = faultFirstTransaction))
  backend.io.ftqPublish    <> io.ftqPublish
  io.ftqRestartPtr         := backend.io.ftqRestartPtr
  backend.io.in            <> io.in
  backend.io.platform      := 0.U.asTypeOf(backend.io.platform)
  backend.io.platform.mtip := io.mtip
  backend.io.bootPc.valid  := true.B
  backend.io.bootPc.bits   := 0x1000.U
  io.debug                 := backend.io.debug
  io.redirect              := backend.io.frontendRedirect
  io.trap                  := backend.observe.trap
  io.trapFire              := backend.observe.trapFire
  io.interrupt             := backend.observe.interrupt

  val mem = backend.io.mem
  mem.feedback                  := 0.U.asTypeOf(mem.feedback)
  mem.loadWakeup                := 0.U.asTypeOf(mem.loadWakeup)
  mem.loadCancel                := 0.U.asTypeOf(mem.loadCancel)
  mem.loadResult                := 0.U.asTypeOf(mem.loadResult)
  mem.completion                := 0.U.asTypeOf(mem.completion)
  mem.release                   := 0.U.asTypeOf(mem.release)
  mem.release.lcommit           := mem.commit.lcommit
  mem.release.scommit           := mem.commit.scommit
  mem.maintenanceRequest.ready  := false.B
  mem.maintenanceResponse.valid := false.B
  mem.maintenanceResponse.bits  := 0.U.asTypeOf(mem.maintenanceResponse.bits)

  val addressValid     = RegInit(false.B)
  val dataValid        = RegInit(false.B)
  val address          = Reg(chiselTypeOf(mem.request.head.bits))
  val data             = Reg(chiselTypeOf(mem.request(3).bits))
  val loadLane         = Reg(UInt(log2Ceil(p.loadPipelineWidth).W))
  val store            = Reg(Bool())
  val granted          = RegInit(false.B)
  val age              = RegInit(0.U(4.W))
  val addressAttempts  = RegInit(0.U(8.W))
  val dataAttempts     = RegInit(0.U(8.W))
  val transactions     = RegInit(0.U(8.W))
  val responses        = RegInit(0.U(8.W))
  val writebacks       = RegInit(0.U(8.W))
  val loadWrites       = RegInit(0.U(8.W))
  val retired          = RegInit(0.U(8.W))
  val storeValue       = RegInit(0.U(p.xlen.W))
  val storeAddressPort = AnsIssueParams.memExus.indexWhere(_.memRole.contains(AnsStoreAddress))
  val storeDataPort    = AnsIssueParams.memExus.indexWhere(_.memRole.contains(AnsStoreData))
  for ((request, port) <- mem.request.zipWithIndex) {
    val isData = port == storeDataPort
    request.ready := (if (isData) !dataValid else !addressValid)
    when(request.fire) {
      if (isData) {
        data := request.bits; dataValid := true.B; dataAttempts := dataAttempts + 1.U
      } else {
        address.elements.foreach { case (name, value) => value := request.bits.elements(name) }
        addressValid := true.B; addressAttempts := addressAttempts + 1.U
        store        := (port == storeAddressPort).B
        loadLane     := (if (port < p.loadPipelineWidth) port else 0).U
      }
    }
    if (!isData) {
      // Releasing the IQ transfers ownership to this model; it does not complete the instruction.
      val feedback = mem.feedback(port).early
      val saved    = RegEnable(request.bits, request.fire)
      feedback.valid          := RegNext(request.fire, false.B)
      feedback.bits.robIdx    := saved.robIdx
      feedback.bits.robUopIdx := saved.robUopIdx
      feedback.bits.lqIdx     := saved.lqIdx.get
      feedback.bits.sqIdx     := saved.sqIdx.get
      feedback.bits.action    := AnsMemFeedbackAction.releaseIq
    }
  }
  val pending          = addressValid && (!store || dataValid)
  mem.nonSpecRequest.valid          := pending && !granted && io.allowGrant
  mem.nonSpecRequest.bits.robIdx    := address.robIdx
  mem.nonSpecRequest.bits.robUopIdx := address.robUopIdx
  when(mem.nonSpecRequest.fire) {
    granted := true.B; transactions := transactions + 1.U; age := 0.U
    assert(address.rs1.get === 0x600.U, "device address operand must survive the real datapath")
    when(store) {
      assert(data.robIdx === address.robIdx && data.robUopIdx === address.robUopIdx)
      storeValue := data.storeData.get
    }
  }
  when(granted && age =/= 15.U)(age := age + 1.U)
  val complete = granted && age >= 3.U && io.finish
  val terminalFault = faultFirstTransaction.B && responses === 0.U
  mem.commit.mmioBusy               := granted
  mem.nonSpecDone.valid             := complete
  mem.nonSpecDone.bits              := mem.nonSpecRequest.bits
  when(complete) {
    granted   := false.B; addressValid := false.B; dataValid := false.B
    responses := responses + 1.U
  }
  for (lane <- mem.loadResult.indices) {
    val result = mem.loadResult(lane)
    result.valid              := complete && !store && loadLane === lane.U
    result.bits.robIdx        := address.robIdx
    result.bits.robUopIdx     := address.robUopIdx
    result.bits.pdest         := address.pdest.get
    result.bits.intWen        := address.wen.get
    result.bits.data          := 0x99.U
    result.bits.mmio          := true.B
    result.bits.exceptionBits := Mux(terminalFault, (1 << ExceptionBits.loadAccessFault).U, 0.U)
    result.bits.value         := Mux(terminalFault, address.rs1.get, 0x99.U)
  }
  for ((event, half) <- mem.completion.zipWithIndex) {
    event.valid              := complete && store
    event.bits.robIdx        := address.robIdx
    event.bits.robUopIdx     := address.robUopIdx
    event.bits.completionIdx := half.U
    event.bits.mmio          := true.B
    event.bits.faultFinal    := terminalFault && (half == 0).B
    event.bits.exceptionBits := Mux(terminalFault && (half == 0).B, (1 << ExceptionBits.storeAccessFault).U, 0.U)
    event.bits.trapValue     := address.rs1.get
  }
  writebacks                        := writebacks + backend.observe.memoryWritebacks
  loadWrites                        := loadWrites + backend.observe.loadWrites
  val commits = backend.io.debug.robCommits
  retired                           := retired + PopCount(commits.commitValid.zip(commits.info).map { case (v, info) =>
    v && (info.commitType === CommitType.load.U || info.commitType === CommitType.store.U)
  })
  io.requestPending                 := pending
  io.nonSpecRequest                 := mem.nonSpecRequest.valid
  io.granted                        := granted
  io.addressAttempts                := addressAttempts
  io.dataAttempts                   := dataAttempts
  io.deviceTransactions             := transactions
  io.terminalResponses              := responses
  io.writebacks                     := writebacks
  io.loadWrites                     := loadWrites
  io.retiredMemory                  := retired
  io.storeValue                     := storeValue
}

class AnsMmioInterruptSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private case class InstructionAt(pc: Int, bits: BigInt)
  private val target                                 = 0x700
  private val handler                                = 0x400
  private def addi(rd:      Int, value: Int): BigInt = (BigInt(value & 0xfff) << 20) | (rd << 7) | 0x13
  private def csrw(addr:    Int): BigInt             = (BigInt(addr) << 20) | (1 << 15) | (1 << 12) | 0x73
  private val mret                                   = BigInt("30200073", 16)
  private def memory(store: Boolean): BigInt         = if (store) BigInt("0041b023", 16) else BigInt("0001b283", 16)

  private class Driver(d: AnsMmioInterruptHarness, expectInterrupt: Boolean = true) {
    val ftq                                                                       =
      new FtqTestDriver(d.io.ftqPublish, d.io.ftqRestartPtr, d.io.redirect, d.clock, d.io.in, Some(() => step()))
    var traps                                                                     = 0
    var trapPcs                                                                   = Vector.empty[BigInt]
    var redirects                                                                 = Vector.empty[(BigInt, Boolean)]
    var commits                                                                   = 0
    def step(n: Int = 1): Unit                                                    = for (_ <- 0 until n) {
      ftq.observe()
      if (d.io.trapFire.peek().litToBoolean) {
        traps += 1; trapPcs :+= d.io.trap.bits.pc.peek().litValue
        d.io.trap.bits.isInterrupt.expect(expectInterrupt.B)
      }
      if (d.io.redirect.valid.peek().litToBoolean) {
        redirects :+= ((d.io.redirect.bits.target.peek().litValue, d.io.redirect.bits.isInterrupt.peek().litToBoolean))
        d.io.redirect.bits.replayInst.expect(false.B)
      }
      commits += d.io.debug.robCommits.commitValid.count(_.peek().litToBoolean)
      d.clock.step()
    }
    def until(condition: => Boolean): Unit                                        = {
      var elapsed = 0
      while (!condition && elapsed < 200) { step(); elapsed += 1 }
      withClue(s"timeout; traps=$traps redirects=$redirects: ")(elapsed should be < 200)
    }
    def send(instr: BigInt, pc: Int, younger: Option[InstructionAt] = None): Unit = {
      d.io.in.foreach { x => x.valid.poke(false.B); IssueTestUtils.zero(x.bits) }
      // This scenario models a frontend that predicted MRET's target and already fetched the MMIO.
      // Publish that control-flow edge before either instruction enters the backend.
      if (instr == mret) younger.foreach(instruction => ftq.publish(pc, 0, instruction.pc, taken = true))
      d.io.in(0).valid.poke(true.B); d.io.in(0).bits.instr.poke(instr.U);
      ftq.anchor(d.io.in(0).bits, pc)
      younger.foreach { instruction =>
        d.io.in(1).valid.poke(true.B)
        d.io.in(1).bits.instr.poke(instruction.bits.U);
        ftq.anchor(d.io.in(1).bits, instruction.pc)
      }
      until(d.io.in(0).ready.peek().litToBoolean)
      step(); d.io.in.foreach(_.valid.poke(false.B))
    }
    def execute(instr: BigInt, pc: Int, redirect: Option[Int] = None): Unit       = {
      val before = commits; val previousRedirects = redirects.size
      send(instr, pc)
      until(
        commits > before && !d.io.debug.rob.recovering.peek().litToBoolean &&
          d.io.debug.rob.occupancy.peek().litValue == 0
      )
      commits shouldBe before + 1
      redirects.drop(previousRedirects) shouldBe redirect.toVector.map(t => (BigInt(t), false))
    }
    def initialize(): Unit                                                        = {
      d.io.in.foreach { x => x.valid.poke(false.B); IssueTestUtils.zero(x.bits) }
      d.io.mtip.poke(false.B); d.io.allowGrant.poke(true.B); d.io.finish.poke(false.B)
      d.reset.poke(true.B); d.clock.step(2); d.reset.poke(false.B); step(4)
      execute(addi(1, handler), 0x1000); execute(csrw(0x305), 0x1004)
      execute(addi(1, 128), 0x1008); execute(csrw(0x304), 0x100c)
      execute(csrw(0x300), 0x1010, Some(0x1014)) // MPIE=1, MIE=0, return to U.
      execute(addi(1, target), 0x1014); execute(csrw(0x341), 0x1018)
      execute(addi(3, 0x600), 0x101c); execute(addi(4, 0x55), 0x1020)
    }
    def expectNoMemory(): Unit                                                    = {
      d.io.nonSpecRequest.expect(false.B); d.io.addressAttempts.expect(0.U); d.io.dataAttempts.expect(0.U)
      d.io.deviceTransactions.expect(0.U); d.io.terminalResponses.expect(0.U)
      d.io.writebacks.expect(0.U); d.io.loadWrites.expect(0.U); d.io.retiredMemory.expect(0.U)
    }
    def expectOneMemory(store: Boolean): Unit                                     = {
      d.io.addressAttempts.expect(1.U); d.io.dataAttempts.expect((if (store) 1 else 0).U)
      d.io.deviceTransactions.expect(1.U); d.io.terminalResponses.expect(1.U)
      d.io.writebacks.expect((if (store) 2 else 1).U) // STA/STD are distinct events for one store.
      d.io.loadWrites.expect((if (store) 0 else 1).U); d.io.retiredMemory.expect(1.U)
      if (store) d.io.storeValue.expect(0x55.U)
    }
  }

  behavior of "MMIO interrupt boundaries"
  for (store <- Seq(false, true)) {
    val name = if (store) "store" else "load"
    it should s"grant the handler MMIO $name when a terminal fault reuses the same ROB index" in {
      test(new AnsMmioInterruptHarness(faultFirstTransaction = true)).withAnnotations(Seq(VerilatorBackendAnnotation)) {
        d =>
          val run             = new Driver(d, expectInterrupt = false); run.initialize()
          val beforeCommits   = run.commits
          val beforeRedirects = run.redirects.size
          val faultPc         = 0x1024
          run.send(memory(store), faultPc)
          run.until(d.io.granted.peek().litToBoolean)
          val owner           = d.io.debug.rob.head.robIdx.peek().litValue
          d.io.finish.poke(true.B)
          run.until(d.io.trap.valid.peek().litToBoolean)
          d.io.trap.bits.pc.expect(faultPc.U)
          d.io.trap.bits.trapValue.expect(0x600.U)
          d.io.retiredMemory.expect(0.U); d.io.loadWrites.expect(0.U)
          run.until(run.traps == 1)
          run.until(!d.io.debug.rob.recovering.peek().litToBoolean && d.io.debug.rob.occupancy.peek().litValue == 0)
          d.io.debug.csr.machine.mepc.expect(faultPc.U)
          d.io.debug.csr.machine.mcause.expect((if (store) 7 else 5).U)
          run.commits shouldBe beforeCommits
          run.redirects.drop(beforeRedirects) shouldBe Vector((BigInt(handler), false))

          // No intervening instruction advances the ROB head: the handler immediately requests MMIO.
          d.io.finish.poke(false.B)
          run.send(memory(store), handler)
          run.until(d.io.granted.peek().litToBoolean)
          d.io.debug.rob.head.robIdx.expect(owner.U)
          d.io.deviceTransactions.expect(2.U); d.io.terminalResponses.expect(1.U)
          d.io.finish.poke(true.B)
          run.until(d.io.retiredMemory.peek().litValue == 1)
          run.step(20)
          d.io.deviceTransactions.expect(2.U); d.io.terminalResponses.expect(2.U)
          d.io.addressAttempts.expect(2.U); d.io.dataAttempts.expect((if (store) 2 else 0).U)
          d.io.writebacks.expect((if (store) 4 else 2).U)
          d.io.loadWrites.expect((if (store) 0 else 1).U)
          d.io.retiredMemory.expect(1.U)
          run.commits shouldBe beforeCommits + 1; run.traps shouldBe 1
          run.redirects.drop(beforeRedirects) shouldBe Vector((BigInt(handler), false))
      }
    }

    it should s"evaluate CSR writes before allowing the younger MMIO $name" in {
      test(new AnsMmioInterruptHarness).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
        for {
          addr          <- Seq(0x304, 0x344)
          takeInterrupt <- Seq(false, true)
        } {
          withClue(s"CSR 0x${addr.toHexString}, interrupt=$takeInterrupt: ") {
            val run             = new Driver(d); run.initialize()
            // Start with no acceptable interrupt; this write either enables MTIP or sets software SSIP.
            run.execute(addi(1, if (addr == 0x304) 0 else 2), 0x1024)
            run.execute(csrw(0x304), 0x1028)
            run.execute(addi(1, 8), 0x102c)
            run.execute(csrw(0x300), 0x1030, Some(0x1034))
            run.execute(addi(1, if (addr == 0x304) 128 else if (takeInterrupt) 2 else 0), 0x1034)
            d.io.mtip.poke((addr == 0x304 && takeInterrupt).B)
            d.io.interrupt.expect(false.B)
            val beforeCommits   = run.commits
            val beforeRedirects = run.redirects.size
            val nextPc          = 0x103c
            run.send(csrw(addr), 0x1038, Some(InstructionAt(nextPc, memory(store))))
            if (takeInterrupt) {
              run.until(d.io.interrupt.peek().litToBoolean); run.expectNoMemory()
              run.until(d.io.trap.valid.peek().litToBoolean)
              d.io.trap.bits.pc.expect(nextPc.U)
              d.io.trap.bits.cause.expect((if (addr == 0x304) 7 else 1).U)
              run.expectNoMemory()
              run.until(run.traps == 1); d.io.mtip.poke(false.B)
              run.until(!d.io.debug.rob.recovering.peek().litToBoolean && d.io.debug.rob.occupancy.peek().litValue == 0)
              run.expectNoMemory(); run.commits shouldBe beforeCommits + 1
              d.io.debug.csr.machine.mepc.expect(nextPc.U)
              run.redirects.drop(beforeRedirects) shouldBe Vector((BigInt(handler), true))
              // Clear software pending too, then prove the target can execute after returning.
              run.execute(addi(1, 0), handler); run.execute(csrw(0x344), handler + 4)
              run.execute(mret, handler + 8, Some(nextPc))
              run.send(memory(store), nextPc)
            }
            run.until(d.io.granted.peek().litToBoolean)
            d.io.finish.poke(true.B); run.until(d.io.retiredMemory.peek().litValue == 1)
            run.step(20); run.expectOneMemory(store)
            run.traps shouldBe (if (takeInterrupt) 1 else 0)
            if (!takeInterrupt) {
              run.commits shouldBe beforeCommits + 2
              run.redirects.drop(beforeRedirects) shouldBe empty
              d.io.debug.rob.recovering.expect(false.B)
            }
          }
        }
      }
    }

    it should s"take the post-MRET interrupt before its target MMIO $name can request permission" in {
      test(new AnsMmioInterruptHarness).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
        val run = new Driver(d); run.initialize()
        d.io.mtip.poke(true.B)
        // A pending source becomes deliverable on MRET; before MRET the old MIE is clear.
        d.io.interrupt.expect(false.B)
        run.send(mret, 0x1024, Some(InstructionAt(target, memory(store))))
        run.until(d.io.interrupt.peek().litToBoolean)
        run.expectNoMemory()
        run.until(d.io.trap.valid.peek().litToBoolean)
        d.io.trap.bits.pc.expect(target.U); run.expectNoMemory()
        run.until(run.traps == 1)
        d.io.mtip.poke(false.B)
        run.until(!d.io.debug.rob.recovering.peek().litToBoolean && d.io.debug.rob.occupancy.peek().litValue == 0)
        run.expectNoMemory(); d.io.debug.csr.machine.mepc.expect(target.U)
        run.trapPcs shouldBe Vector(BigInt(target))
        run.redirects.last shouldBe ((BigInt(handler), true))
        // Positive control: after the handler returns with IRQ cleared, the same target really executes.
        run.execute(mret, handler, Some(target))
        run.send(memory(store), target)
        run.until(d.io.granted.peek().litToBoolean)
        d.io.finish.poke(true.B)
        run.until(d.io.retiredMemory.peek().litValue == 1)
        run.step(20); run.expectOneMemory(store); run.traps shouldBe 1
      }
    }
    for (afterGrant <- Seq(false, true)) {
      it should s"finish the head MMIO $name once when IRQ arrives ${if (afterGrant) "after" else "before"} permission" in {
        test(new AnsMmioInterruptHarness).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
          val run = new Driver(d); run.initialize(); run.execute(mret, 0x1024, Some(target))
          d.io.allowGrant.poke(afterGrant.B)
          run.send(memory(store), target)
          run.until(
            d.io.requestPending.peek().litToBoolean && d.io.debug.rob.head.valid.peek().litToBoolean &&
              d.io.debug.rob.head.ftqOffset.peek().litValue == run.ftq.offset(target)
          )
          if (afterGrant) run.until(d.io.granted.peek().litToBoolean)
          d.io.mtip.poke(true.B); d.io.interrupt.expect(true.B)
          run.step(7)
          d.io.trap.valid.expect(false.B); d.io.writebacks.expect(0.U); d.io.retiredMemory.expect(0.U)
          d.io.deviceTransactions.expect((if (afterGrant) 1 else 0).U)
          d.io.allowGrant.poke(true.B); run.until(d.io.granted.peek().litToBoolean)
          d.io.finish.poke(true.B)
          run.until(d.io.trap.valid.peek().litToBoolean)
          d.io.trap.bits.pc.expect((target + 4).U)
          run.expectOneMemory(store) // Retirement must already precede trap.valid.
          run.until(run.traps == 1); d.io.mtip.poke(false.B)
          d.io.debug.csr.machine.mepc.expect((target + 4).U)
          run.until(!d.io.debug.rob.recovering.peek().litToBoolean && d.io.debug.rob.occupancy.peek().litValue == 0)
          run.step(20); run.expectOneMemory(store)
          run.traps shouldBe 1; run.trapPcs shouldBe Vector(BigInt(target + 4))
          run.redirects.last shouldBe ((BigInt(handler), true))
        }
      }
    }
  }
}
