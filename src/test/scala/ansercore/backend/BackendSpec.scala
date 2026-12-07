package ansercore.backend

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.BeforeAndAfterEach
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import ansercore.backend.Bundles._
import ansercore.backend.decode.AnsDecodeExceptionBits
import ansercore.backend.dispatch.AnsDispatchParams

/** Backend external-interface tests. Frontend, platform, memory and debug are visible; ROB/CSR/IQ wiring stays
  * internal. CtrlBlockSpec covers direct control-bus driving. The full backend uses Verilator to avoid per-cycle
  * interpreted simulation overhead across all IQs.
  */
class BackendSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers with BeforeAndAfterEach {
  private val params                              = BundleParams(renameWidth = 4)
  private val frontends                           = scala.collection.mutable.Map.empty[AnsBackend, FtqTestDriver]
  private def front(d: AnsBackend): FtqTestDriver = frontends(d)

  override protected def afterEach(): Unit = {
    // Drivers reference their DUT; release each elaborated backend between cases.
    frontends.clear()
    super.afterEach()
  }

  private def rType(funct7: Int, rs2: Int, rs1: Int, funct3: Int, rd: Int, opcode: Int): BigInt =
    (BigInt(funct7) << 25) | (BigInt(rs2) << 20) | (BigInt(rs1) << 15) |
      (BigInt(funct3) << 12) | (BigInt(rd) << 7) | BigInt(opcode)

  private def iType(imm: Int, rs1: Int, funct3: Int, rd: Int, opcode: Int): BigInt =
    (BigInt(imm & 0xfff) << 20) | (BigInt(rs1) << 15) |
      (BigInt(funct3) << 12) | (BigInt(rd) << 7) | BigInt(opcode)

  private def fma(rs3: Int, fmt: Int, rs2: Int, rs1: Int, rm: Int, rd: Int, opcode: Int): BigInt =
    (BigInt(rs3) << 27) | (BigInt(fmt) << 25) | (BigInt(rs2) << 20) |
      (BigInt(rs1) << 15) | (BigInt(rm) << 12) | (BigInt(rd) << 7) | BigInt(opcode)

  private def clearStatic(inst: StaticInst): Unit = {
    inst.instr.poke(0.U)
    inst.fetchFaultSecondHalf.poke(false.B)

    inst.exceptionBits.poke(0.U)
    inst.isLastInFtqEntry.poke(false.B)
    inst.ftqPtr.value.poke(0.U)
    inst.ftqPtr.flag.poke(false.B)
    inst.ftqOffset.poke(0.U)
  }

  private def idle(dut: AnsBackend): Unit = {
    import ansercore.backend.issue.IssueTestUtils.zero
    zero(dut.io.platform); zero(dut.io.bootPc)
    zero(dut.io.mem.nonSpecRequest.bits); dut.io.mem.nonSpecRequest.valid.poke(false.B)
    zero(dut.io.mem.nonSpecDone); zero(dut.io.mem.maintenanceResponse.bits)
    dut.io.mem.maintenanceResponse.valid.poke(false.B); dut.io.mem.maintenanceRequest.ready.poke(false.B)
    Seq(
      dut.io.mem.feedback,
      dut.io.mem.loadWakeup,
      dut.io.mem.loadCancel,
      dut.io.mem.loadResult,
      dut.io.mem.completion,
      dut.io.mem.release,
      dut.io.mem.commit.mmioBusy,
    ).foreach(zero)
    dut.io.mem.request.foreach(_.ready.poke(false.B))
    for (lane <- 0 until params.renameWidth) {
      dut.io.in(lane).valid.poke(false.B)
      clearStatic(dut.io.in(lane).bits)
    }
  }

  private def resetBackend(dut: AnsBackend): Unit = {
    frontends(dut) =
      new FtqTestDriver(dut.io.ftqPublish, dut.io.ftqRestartPtr, dut.io.frontendRedirect, dut.clock, dut.io.in)
    dut.reset.poke(true.B)
    idle(dut)
    front(dut).step()
    dut.reset.poke(false.B)
    front(dut).step(4)
  }

  private def drive(dut: AnsBackend, lane: Int, instr: BigInt, pc: Int = 0x1000): Unit = {
    dut.io.in(lane).valid.poke(true.B)
    clearStatic(dut.io.in(lane).bits)
    dut.io.in(lane).bits.instr.poke(instr.U)

    front(dut).anchor(dut.io.in(lane).bits, pc)
  }

  behavior of "AnsBackend"

  it should "accept a group at T0 and expose the T1 result at T1" in {
    test(new AnsBackend(params)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      resetBackend(dut)
      val addi = iType(11, 0, 0, 1, 0x13)
      drive(dut, 0, addi, pc = 0x2000)
      dut.io.in(0).ready.expect(true.B)
      front(dut).step()
      dut.io.in(0).valid.poke(false.B)

      dut.io.debug.renameInValid(0).expect(true.B)
      dut.io.debug.renameIn(0).instr.expect(addi.U)
      front(dut).pcFor(dut.io.debug.renameIn(0).ftqPtr, dut.io.debug.renameIn(0).ftqOffset) shouldBe BigInt(0x2000)
      dut.io.debug.renameIn(0).fuOpType.expect(ALUOpType.add)

      front(dut).step()
      dut.io.debug.renameInValid(0).expect(false.B)
    }
  }

  it should "drive both RAT banks and the FMA third source from the decoded group" in {
    test(new AnsBackend(params)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      resetBackend(dut)
      drive(dut, 0, fma(13, 0, 12, 11, 0, 10, 0x43))
      dut.io.debug.intRat(0)(0).addr.expect(11.U)
      dut.io.debug.intRat(0)(1).addr.expect(12.U)
      dut.io.debug.fpRat(0)(0).addr.expect(11.U)
      dut.io.debug.fpRat(0)(1).addr.expect(12.U)
      dut.io.debug.fpRat(0)(2).addr.expect(13.U)

      front(dut).step()
      dut.io.in(0).valid.poke(false.B)
      dut.io.debug.renameIn(0).logicalSrc(2).expect(13.U)
      dut.io.debug.renameIn(0).srcType(2).expect(SrcType.floating.U)
    }
  }

  it should "fuse a safe same-block pair and expose fusion metadata" in {
    test(new AnsBackend(params)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      resetBackend(dut)
      drive(dut, 0, iType(1, 6, 1, 5, 0x13)) // slli x5, x6, 1
      drive(dut, 1, rType(0, 7, 5, 0, 5, 0x33), pc = 0x1004) // add x5, x5, x7
      front(dut).step()
      dut.io.in.foreach(_.valid.poke(false.B))

      dut.io.debug.renameInValid(0).expect(true.B)
      dut.io.debug.renameInValid(1).expect(false.B)
      dut.io.debug.renameIn(0).fuType.expect(FuType.bku.U)
      dut.io.debug.renameIn(0).fuOpType.expect(BKUOpType.sh1add)
      dut.io.debug.renameIn(0).logicalSrc(1).expect(7.U)
      dut.io.debug.renameIn(0).srcType(1).expect(SrcType.integer.U)
      dut.io.debug.fusionInfo(0).rs2FromRs2.expect(true.B)
      dut.io.debug.renameIn(0).retireCount.expect(2.U)
      dut.io.debug.renameIn(0).lastIsRvc.expect(false.B)
      var cycles = 0
      while (!dut.io.ftqCommit.valid.peek().litToBoolean && cycles < 100) {
        front(dut).step(); cycles += 1
      }
      cycles should be < 100
      dut.io.debug.robCommits.info(0).retireCount.expect(2.U)
      dut.io.ftqCommit.bits.ftqOffset.expect(2.U)
    }
  }

  for {
    (fetchBit, cause, unifiedBit) <- Seq(
                                       (FetchExceptionBits.pageFault, 12, AnsDecodeExceptionBits.fetchPageFault),
                                       (FetchExceptionBits.accessFault, 1, AnsDecodeExceptionBits.fetchAccessFault),
                                     )
    second                        <- Seq(false, true)
  } {
    it should s"recover fetch fault $cause at halfword ${if (second) 1 else 0} despite an illegal placeholder" in {
      test(new AnsBackend(params)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        resetBackend(dut)
        drive(dut, 0, 0, pc = 0xffe)
        dut.io.in(0).bits.exceptionBits.poke((BigInt(1) << fetchBit).U)
        dut.io.in(0).bits.fetchFaultSecondHalf.poke(second.B)

        front(dut).step()
        dut.io.in(0).valid.poke(false.B)

        val bits     = dut.io.debug.renameIn(0).exceptionBits.peek().litValue
        val expected = BigInt(1) << unifiedBit
        (bits & expected) shouldBe expected
        dut.io.debug.renameIn(0).fetchFaultSecondHalf.expect(second.B)

        front(dut).step(45)
        dut.io.debug.csr.machine.mepc.expect(0xffe.U)
        dut.io.debug.csr.machine.mtval.expect((0xffe + (if (second) 2 else 0)).U)
        dut.io.debug.csr.machine.mcause.expect(cause.U)
        dut.io.debug.csr.machine.minstret.expect(0.U)
        dut.io.debug.rob.recovering.expect(false.B)
      }
    }
  }

  it should "report an illegal instruction through the internal CSR trap bus" in {
    test(new AnsBackend(params)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      resetBackend(dut)
      drive(dut, 0, 0) // table miss -> illegal
      front(dut).step()
      dut.io.in(0).valid.poke(false.B)

      val bits      = dut.io.debug.renameIn(0).exceptionBits.peek().litValue
      val expected  = BigInt(1) << AnsDecodeExceptionBits.illegalInstruction
      (bits & expected) shouldBe expected
      dut.io.debug.trapInstInfo.valid.expect(true.B)
      dut.io.debug.trapInstInfo.bits.instr.expect(0.U)
      var redirects = 0
      for (_ <- 0 until 45) {
        dut.io.debug.robCommits.commitValid.foreach(_.expect(false.B))
        if (dut.io.frontendRedirect.valid.peek().litToBoolean) {
          redirects += 1
          dut.io.frontendRedirect.bits.flushItself.expect(true.B)
          dut.io.frontendRedirect.bits.robIdx.expect(0.U)
        }
        front(dut).step()
      }
      redirects shouldBe 1
      dut.io.debug.rob.recovering.expect(false.B)
      dut.io.debug.rob.occupancy.expect(0.U)
    }
  }

  it should "rename a decode group and dispatch it to the internal IQ buses" in {
    test(new AnsBackend(params)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      resetBackend(dut)
      drive(dut, 0, iType(1, 0, 0, 1, 0x13), pc = 0x1000) // addi x1, x0, 1
      drive(dut, 1, iType(2, 1, 0, 2, 0x13), pc = 0x1004) // addi x2, x1, 2
      front(dut).step()
      dut.io.in.foreach(_.valid.poke(false.B))
      front(dut).step()

      dut.io.debug.iqEnq(AnsDispatchParams.iqEnqPort(AnsDispatchParams.intIQ0)).valid.expect(true.B)
      dut.io.debug.iqEnq(AnsDispatchParams.iqEnqPort(AnsDispatchParams.intIQ0)).bits.pdest.expect(1.U)
      dut.io.debug.iqEnq(AnsDispatchParams.iqEnqPort(AnsDispatchParams.intIQ1)).valid.expect(true.B)
      dut.io.debug.iqEnq(AnsDispatchParams.iqEnqPort(AnsDispatchParams.intIQ1)).bits.psrc(0).expect(1.U)
      dut.io.debug.iqEnq(AnsDispatchParams.iqEnqPort(AnsDispatchParams.intIQ1)).bits.pdest.expect(2.U)
    }
  }
  it should "redirect a younger mispredicted branch before the blocked head load retires" in {
    test(new AnsBackend(params)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      resetBackend(d)
      drive(d, 0, BigInt("00003083", 16), 0x1000) // ld x1,0(x0), no memory response
      drive(d, 1, BigInt("0080006f", 16), 0x1004) // jal x0,+8
      drive(d, 2, iType(1, 0, 0, 2, 0x13), 0x1008)
      front(d).step(); d.io.in.foreach(_.valid.poke(false.B))
      var cycles = 0
      while (!d.io.frontendRedirect.valid.peek().litToBoolean && cycles < 80) {
        d.io.debug.robCommits.commitValid.foreach(_.expect(false.B))
        front(d).step(); cycles += 1
      }
      cycles should be < 80
      d.io.frontendRedirect.bits.isBranch.expect(true.B)
      d.io.frontendRedirect.bits.target.expect(0x100c.U)
      d.io.debug.robCommits.commitValid.foreach(_.expect(false.B))
      d.io.debug.csr.machine.minstret.expect(0.U)
      front(d).step(3)
    }
  }

  it should "retire a correctly predicted jump without a redirect or a target-table update" in {
    test(new AnsBackend(params)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      resetBackend(d)
      front(d).publish(0x1000, 0, 0x1008, taken = true)
      front(d).publish(0x1008, 6, 0x1018)
      drive(d, 0, BigInt("0080006f", 16), 0x1000)
      front(d).step(); d.io.in.foreach(_.valid.poke(false.B))
      var retired = 0
      for (_ <- 0 until 45) {
        d.io.frontendRedirect.valid.expect(false.B)
        retired += d.io.debug.robCommits.commitValid.count(_.peek().litToBoolean)
        front(d).step()
      }
      retired shouldBe 1
      d.io.debug.csr.machine.minstret.expect(1.U)
    }
  }

  it should "keep a noncompact fetch PC distinct from its low-address alias through the CSR trap" in {
    test(new AnsBackend(params)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      resetBackend(d)
      val bad = BigInt("0001000000001000", 16)
      front(d).publish(bad, 0, bad + 4, fault = true)
      val in  = d.io.in(0)
      clearStatic(in.bits); in.bits.instr.poke(0x13.U);
      front(d).anchor(in.bits, bad)
      in.bits.exceptionBits.poke((BigInt(1) << FetchExceptionBits.accessFault).U)
      in.bits.fetchFaultSecondHalf.poke(false.B);
      in.valid.poke(true.B); front(d).step(); in.valid.poke(false.B)
      front(d).step(45)
      d.io.debug.csr.machine.mepc.expect(bad.U); d.io.debug.csr.machine.mtval.expect(bad.U)
      d.io.debug.csr.machine.mcause.expect(1.U); d.io.debug.csr.machine.minstret.expect(0.U)
    }
  }

  for (width <- Seq(4, 8)) {
    it should s"retire a stream beyond ROB capacity and pointer wrap with $width retirement lanes without leaking rename resources" in {
      test(new AnsBackend(params.copy(commitWidth = width))).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        resetBackend(dut)
        var accepted = 0
        var retired  = 0
        frontends(dut) = new FtqTestDriver(
          dut.io.ftqPublish,
          dut.io.ftqRestartPtr,
          dut.io.frontendRedirect,
          dut.clock,
          dut.io.in,
          Some { () =>
            for (lane <- 0 until width if dut.io.debug.robCommits.commitValid(lane).peek().litToBoolean)
              retired += dut.io.debug.robCommits.info(lane).retireCount.peek().litValue.toInt
            dut.clock.step()
          },
        )
        var cycles = 0
        while ((accepted < 300 || retired < 300) && cycles < 2000) {
          idle(dut)
          if (accepted < 300) drive(dut, 0, iType(17, 0, 0, 1, 0x13), pc = 0x1000 + accepted * 4)
          if (accepted < 300 && dut.io.in(0).ready.peek().litToBoolean) accepted += 1
          dut.io.frontendRedirect.valid.expect(false.B)
          front(dut).step()
          cycles += 1
        }
        accepted shouldBe 300
        retired shouldBe 300
        idle(dut)
        front(dut).step(5)
        dut.io.debug.rob.occupancy.expect(0.U)
        dut.io.debug.rob.rabOccupancy.expect(0.U)
      }
    }

  }
}
