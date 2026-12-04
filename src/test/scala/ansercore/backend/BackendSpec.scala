package ansercore.backend

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import ansercore.backend.Bundles._
import ansercore.backend.decode.AnsDecodeExceptionBits
import ansercore.backend.dispatch.AnsDispatchParams

/** Backend 对外接口测试。
  *
  * Backend 暴露前端、平台、访存接口和 debug 镜像；ROB/CSR/IQ 的连接在内部。需要直接驱动控制总线的用例放在 CtrlBlockSpec。完整后端包含全部 IQ，使用 Verilator 避免 Treadle
  * 的逐拍解释开销。
  */
class BackendSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private val params = BundleParams(renameWidth = 4)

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
    inst.pc.poke(0.U)
    inst.fetchFaultAddress.valid.poke(false.B)
    inst.fetchFaultAddress.bits.poke(0.U)
    inst.exceptionBits.poke(0.U)
    inst.predictedTaken.poke(false.B)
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
    dut.reset.poke(true.B)
    idle(dut)
    dut.clock.step()
    dut.reset.poke(false.B)
    dut.clock.step(4)
  }

  private def drive(dut: AnsBackend, lane: Int, instr: BigInt, pc: Int = 0x1000): Unit = {
    dut.io.in(lane).valid.poke(true.B)
    clearStatic(dut.io.in(lane).bits)
    dut.io.in(lane).bits.instr.poke(instr.U)
    dut.io.in(lane).bits.pc.poke(pc.U)
    dut.io.in(lane).bits.ftqPtr.value.poke(((pc >> 4) & 63).U)
    dut.io.in(lane).bits.ftqPtr.flag.poke((((pc >> 10) & 1) != 0).B)
    dut.io.in(lane).bits.ftqOffset.poke(((pc & 15) / 2).U)
  }

  behavior of "AnsBackend"

  it should "accept a group at T0 and expose the T1 result at T1" in {
    test(new AnsBackend(params)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      resetBackend(dut)
      val addi = iType(11, 0, 0, 1, 0x13)
      drive(dut, 0, addi, pc = 0x2000)
      dut.io.in(0).ready.expect(true.B)
      dut.clock.step()
      dut.io.in(0).valid.poke(false.B)

      dut.io.debug.renameInValid(0).expect(true.B)
      dut.io.debug.renameIn(0).instr.expect(addi.U)
      dut.io.debug.renameIn(0).pc.expect(0x2000.U)
      dut.io.debug.renameIn(0).fuOpType.expect(ALUOpType.add)

      dut.clock.step()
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

      dut.clock.step()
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
      dut.clock.step()
      dut.io.in.foreach(_.valid.poke(false.B))

      dut.io.debug.renameInValid(0).expect(true.B)
      dut.io.debug.renameInValid(1).expect(false.B)
      dut.io.debug.renameIn(0).fuType.expect(FuType.bku.U)
      dut.io.debug.renameIn(0).fuOpType.expect(BKUOpType.sh1add)
      dut.io.debug.renameIn(0).logicalSrc(1).expect(7.U)
      dut.io.debug.renameIn(0).srcType(1).expect(SrcType.integer.U)
      dut.io.debug.fusionInfo(0).rs2FromRs2.expect(true.B)
      dut.io.debug.renameIn(0).retireCount.expect(2.U)
      dut.io.debug.renameIn(0).nextPc.expect(0x1008.U)
      var cycles = 0
      while (!dut.io.ftqCommit.valid.peek().litToBoolean && cycles < 100) {
        dut.clock.step(); cycles += 1
      }
      cycles should be < 100
      dut.io.debug.robCommits.info(0).retireCount.expect(2.U)
      dut.io.ftqCommit.bits.ftqOffset.expect(2.U)
    }
  }

  it should "preserve a cross-page fetch fault address through decode and the precise trap" in {
    test(new AnsBackend(params)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      resetBackend(dut)
      drive(dut, 0, iType(1, 0, 0, 1, 0x13), pc = 0xffe)
      dut.io.in(0).bits.exceptionBits.poke((BigInt(1) << FetchExceptionBits.pageFault).U)
      dut.io.in(0).bits.fetchFaultAddress.valid.poke(true.B)
      dut.io.in(0).bits.fetchFaultAddress.bits.poke(0x1000.U)
      dut.clock.step()
      dut.io.in(0).valid.poke(false.B)

      val bits     = dut.io.debug.renameIn(0).exceptionBits.peek().litValue
      val expected = BigInt(1) << AnsDecodeExceptionBits.fetchPageFault
      (bits & expected) shouldBe expected
      dut.io.debug.renameIn(0).fetchFaultAddress.valid.expect(true.B)
      dut.io.debug.renameIn(0).fetchFaultAddress.bits.expect(0x1000.U)
      dut.clock.step(45)
      dut.io.debug.csr.mepc.expect(0xffe.U)
      dut.io.debug.csr.mtval.expect(0x1000.U)
      dut.io.debug.csr.mcause.expect(12.U)
      dut.io.debug.csr.minstret.expect(0.U)
      dut.io.debug.rob.recovering.expect(false.B)
    }
  }

  it should "report an illegal instruction through the internal CSR trap bus" in {
    test(new AnsBackend(params)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      resetBackend(dut)
      drive(dut, 0, 0) // table miss -> illegal
      dut.clock.step()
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
        dut.clock.step()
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
      dut.clock.step()
      dut.io.in.foreach(_.valid.poke(false.B))
      dut.clock.step()

      dut.io.debug.iqEnq(AnsDispatchParams.iqEnqPort(AnsDispatchParams.intIQ0)).valid.expect(true.B)
      dut.io.debug.iqEnq(AnsDispatchParams.iqEnqPort(AnsDispatchParams.intIQ0)).bits.pdest.expect(1.U)
      dut.io.debug.iqEnq(AnsDispatchParams.iqEnqPort(AnsDispatchParams.intIQ1)).valid.expect(true.B)
      dut.io.debug.iqEnq(AnsDispatchParams.iqEnqPort(AnsDispatchParams.intIQ1)).bits.psrc(0).expect(1.U)
      dut.io.debug.iqEnq(AnsDispatchParams.iqEnqPort(AnsDispatchParams.intIQ1)).bits.pdest.expect(2.U)
    }
  }
  for (width <- Seq(4, 8)) {
    it should s"retire a stream beyond ROB capacity and pointer wrap with $width retirement lanes without leaking rename resources" in {
      test(new AnsBackend(params.copy(commitWidth = width))).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        resetBackend(dut)
        var accepted = 0
        var retired  = 0
        var cycles   = 0
        while ((accepted < 300 || retired < 300) && cycles < 2000) {
          idle(dut)
          if (accepted < 300) drive(dut, 0, iType(17, 0, 0, 1, 0x13), pc = 0x1000 + accepted * 4)
          if (accepted < 300 && dut.io.in(0).ready.peek().litToBoolean) accepted += 1
          for (lane <- 0 until width if dut.io.debug.robCommits.commitValid(lane).peek().litToBoolean)
            retired += dut.io.debug.robCommits.info(lane).retireCount.peek().litValue.toInt
          dut.io.frontendRedirect.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        accepted shouldBe 300
        retired shouldBe 300
        idle(dut)
        dut.clock.step(5)
        dut.io.debug.rob.occupancy.expect(0.U)
        dut.io.debug.rob.rabOccupancy.expect(0.U)
      }
    }

  }
}
