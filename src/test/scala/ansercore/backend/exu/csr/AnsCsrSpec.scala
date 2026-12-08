package ansercore.backend.exu.csr

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero

class AnsCsrSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private def init(d: AnsCsr): Unit                                                                         = {
    zero(d.io.xretTargetConsumed)
    zero(d.io.exec.bits)
    d.io.exec.valid.poke(false.B)
    d.io.result.ready.poke(false.B)
    zero(d.io.platform)
    zero(d.io.trapRequest.bits)
    d.io.trapRequest.valid.poke(false.B)
    d.io.trapResponse.ready.poke(false.B)
    d.io.head.valid.poke(true.B)
    d.io.head.bits.poke(7.U)
    zero(d.io.fflags)
    d.io.dirtyFs.poke(false.B)
    d.io.retired.poke(0.U)
    d.clock.step()
  }
  private def drive(d: AnsCsr, op: UInt, addr: Int = 0, value: BigInt = 0, rs1: Int = 1, rd: Int = 1): Unit = {
    zero(d.io.exec.bits)
    val in = d.io.exec.bits
    in.op.get.poke(op)
    in.robIdx.poke(7.U)
    in.rs1.get.poke(value.U)
    in.wen.get.poke((rd != 0).B)
    in.raw.get.poke(((BigInt(addr) << 20) | (rs1 << 15) | (rd << 7) | 0x73).U)
    d.io.exec.valid.poke(true.B)
    d.io.exec.ready.expect(true.B)
    d.clock.step()
    d.io.exec.valid.poke(false.B)
    d.io.result.valid.expect(true.B)
  }
  private def finish(d: AnsCsr): Unit                                                                       = {
    d.io.result.ready.poke(true.B)
    d.clock.step()
    d.io.result.ready.poke(false.B)
    if (d.io.xretTarget.valid.peek().litToBoolean) {
      d.io.xretTargetConsumed.valid.poke(true.B)
      d.io.xretTargetConsumed.bits.poke(d.io.xretTarget.bits.robIdx.peek())
      d.clock.step()
      d.io.xretTargetConsumed.valid.poke(false.B)
    }
  }
  private def write(d: AnsCsr, addr: Int, value: BigInt): Unit                                              = {
    drive(d, CSROpType.csrrw, addr, value)
    d.io.result.bits.exceptionBits.expect(0.U)
    finish(d)
  }
  behavior of "AnsCsr"
  it should "refetch only the conservative CSR classes while preserving all six access forms" in {
    test(new AnsCsr()) { d =>
      init(d)
      // Golden microarchitectural policy classification; do not derive the oracle from the catalog.
      val noRefetch = Seq(
        AnsCsrAddress.mscratch,
        AnsCsrAddress.sscratch,
        AnsCsrAddress.mepc,
        AnsCsrAddress.sepc,
        AnsCsrAddress.mcause,
        AnsCsrAddress.scause,
        AnsCsrAddress.mtval,
        AnsCsrAddress.stval,
        AnsCsrAddress.mtvec,
        AnsCsrAddress.stvec,
        AnsCsrAddress.medeleg,
        AnsCsrAddress.mcycle,
        AnsCsrAddress.minstret,
        AnsCsrAddress.mcountinhibit,
        AnsCsrAddress.mcounteren,
        AnsCsrAddress.scounteren,
        AnsCsrAddress.mie,
        AnsCsrAddress.sie,
        AnsCsrAddress.mip,
        AnsCsrAddress.sip,
        AnsCsrAddress.mideleg,
        AnsCsrAddress.menvcfg,
        AnsCsrAddress.stimecmp,
      )
      for (addr <- noRefetch) {
        drive(d, CSROpType.csrrw, addr, 0)
        withClue(s"CSR 0x${addr.toHexString}: ") {
          d.io.result.bits.exceptionBits.expect(0.U)
          d.io.result.bits.commitSelfFlush.expect(false.B)
          d.clock.step(2)
          d.io.result.valid.expect(true.B)
          d.io.result.bits.commitSelfFlush.expect(false.B)
        }
        finish(d)
      }
      val accesses  = Seq(
        (CSROpType.csrrw, 15),
        (CSROpType.csrrs, 47),
        (CSROpType.csrrc, 32),
        (CSROpType.csrrwi, 3),
        (CSROpType.csrrsi, 35),
        (CSROpType.csrrci, 32),
      )
      for ((op, expected) <- accesses) {
        write(d, AnsCsrAddress.mscratch, 32)
        drive(d, op, AnsCsrAddress.mscratch, 15, rs1 = 3)
        d.io.result.bits.data(0).expect(32.U)
        d.io.state.machine.mscratch.expect(expected.U)
        d.io.result.bits.commitSelfFlush.expect(false.B)
        finish(d)
      }
      for (
        addr <- Seq(
                  AnsCsrAddress.mstatus,
                  AnsCsrAddress.sstatus,
                  AnsCsrAddress.fflags,
                  AnsCsrAddress.frm,
                  AnsCsrAddress.fcsr,
                  AnsCsrAddress.misa,
                )
      ) {
        drive(
          d,
          CSROpType.csrrw,
          addr,
          if (addr == AnsCsrAddress.mstatus || addr == AnsCsrAddress.sstatus) 1 << 13 else 0,
        )
        d.io.result.bits.exceptionBits.expect(0.U)
        d.io.result.bits.commitSelfFlush.expect(true.B)
        finish(d)
      }
      for (op <- Seq(CSROpType.csrrs, CSROpType.csrrc, CSROpType.csrrsi, CSROpType.csrrci)) {
        drive(d, op, AnsCsrAddress.mstatus, 0, rs1 = 0)
        d.io.result.bits.commitSelfFlush.expect(false.B)
        finish(d)
      }
      for (addr <- Seq(0x777, AnsCsrAddress.mhartid)) {
        drive(d, CSROpType.csrrw, addr, 1)
        d.io.result.bits.exceptionBits.expect((1 << ExceptionBits.illegalInstruction).U)
        d.io.result.bits.commitSelfFlush.expect(false.B)
        finish(d)
      }
    }
  }

  it should "reevaluate enables pending bits and delegation before releasing the CSR result" in {
    test(new AnsCsr()) { d =>
      init(d)
      def update(addr: Int, value: BigInt, pending: Boolean): Unit = {
        drive(d, CSROpType.csrrw, addr, value)
        d.io.result.bits.exceptionBits.expect(0.U)
        d.io.result.bits.commitSelfFlush.expect(false.B)
        d.io.interrupt.valid.expect(pending.B)
        d.clock.step(2)
        d.io.interrupt.valid.expect(pending.B)
        finish(d)
      }
      write(d, AnsCsrAddress.mstatus, 8)      // MIE=1
      // No source enabled yet.
      d.io.platform.mtip.poke(true.B)
      update(AnsCsrAddress.mie, 128, true)
      d.io.interrupt.bits.cause.expect(AnsTrapCause.MachineTimerInterrupt.U)
      update(AnsCsrAddress.mie, 128, true)    // An unchanged write still evaluates the current pending source.
      update(AnsCsrAddress.mie, 0, false)
      d.io.platform.mtip.poke(false.B)
      update(AnsCsrAddress.mie, 2, false)
      update(AnsCsrAddress.mip, 2, true)
      d.io.interrupt.bits.cause.expect(AnsTrapCause.SupervisorSoftwareInterrupt.U)
      update(AnsCsrAddress.mip, 0, false)
      update(AnsCsrAddress.mip, 2, true)
      update(AnsCsrAddress.mideleg, 2, false) // Delegated SSIP is masked while running in M.
      update(AnsCsrAddress.mideleg, 0, true)
      update(AnsCsrAddress.mideleg, 2, false)
      update(AnsCsrAddress.sie, 0, false)
      write(d, AnsCsrAddress.mstatus, 0x802)  // MPP=S, SIE=1.
      drive(d, CSROpType.mret)
      d.io.result.bits.commitSelfFlush.expect(true.B)
      finish(d)
      d.io.state.privilege.expect(1.U)
      update(AnsCsrAddress.sie, 2, true)
      d.io.interrupt.bits.targetPrivilege.expect(1.U)
      update(AnsCsrAddress.sip, 0, false)
      update(AnsCsrAddress.sip, 2, true)
      update(AnsCsrAddress.sie, 0, false)
    }
  }

  it should "reevaluate Sstc writes without requiring refetch" in {
    test(new AnsCsr()) { d =>
      init(d)
      write(d, AnsCsrAddress.mstatus, 8)
      write(d, AnsCsrAddress.mie, 32)
      d.io.platform.time.valid.poke(true.B)
      d.io.platform.time.bits.poke(100.U)
      def update(addr: Int, value: BigInt, pending: Boolean): Unit = {
        drive(d, CSROpType.csrrw, addr, value)
        d.io.result.bits.exceptionBits.expect(0.U)
        d.io.result.bits.commitSelfFlush.expect(false.B)
        d.io.interrupt.valid.expect(pending.B)
        finish(d)
      }
      update(AnsCsrAddress.stimecmp, 50, false) // STCE=0 still selects software STIP.
      update(AnsCsrAddress.menvcfg, BigInt(1) << 63, true)
      d.io.interrupt.bits.cause.expect(AnsTrapCause.SupervisorTimerInterrupt.U)
      update(AnsCsrAddress.stimecmp, 101, false)
      update(AnsCsrAddress.stimecmp, 100, true)
      update(AnsCsrAddress.menvcfg, 0, false)
    }
  }

  it should "execute CSR RMW once under backpressure and distinguish x0 from a zero-valued register" in {
    test(new AnsCsr()) { d =>
      init(d)
      drive(d, CSROpType.csrrw, AnsCsrAddress.mscratch, 0x51)
      d.io.result.bits.data(0).expect(0.U)
      d.io.state.machine.mscratch.expect(0x51.U)
      d.clock.step(4)
      d.io.result.valid.expect(true.B)
      d.io.state.machine.mscratch.expect(0x51.U)
      finish(d)
      drive(d, CSROpType.csrrs, AnsCsrAddress.mscratch, 0, rs1    = 0)
      d.io.result.bits.data(0).expect(0x51.U)
      d.io.result.bits.commitSelfFlush.expect(false.B)
      finish(d)
      drive(d, CSROpType.csrrs, AnsCsrAddress.mhartid, 0, rs1     = 1)
      d.io.result.bits.exceptionBits.expect((1 << ExceptionBits.illegalInstruction).U)
      finish(d)
      drive(d, CSROpType.csrrs, AnsCsrAddress.mhartid, 0, rs1     = 0)
      d.io.result.bits.exceptionBits.expect(0.U)
      finish(d)
      drive(d, CSROpType.csrrwi, AnsCsrAddress.mscratch, 999, rs1 = 17)
      d.io.state.machine.mscratch.expect(17.U)
      finish(d)
      drive(d, CSROpType.csrrci, AnsCsrAddress.mscratch, 999, rs1 = 1)
      d.io.result.bits.data(0).expect(17.U)
      d.io.state.machine.mscratch.expect(16.U)
      finish(d)
      drive(d, CSROpType.csrrw, 0x777, 1)
      d.io.result.bits.exceptionBits.expect((1 << ExceptionBits.illegalInstruction).U)
      finish(d)
      d.io.platform.seip.poke(true.B)
      drive(d, CSROpType.csrrs, AnsCsrAddress.mip, 2, rs1         = 1)
      d.io.result.bits.data(0).expect(512.U)
      finish(d)
      d.io.platform.seip.poke(false.B)
      drive(d, CSROpType.csrrs, AnsCsrAddress.mip, 0, rs1         = 0)
      d.io.result.bits.data(0).expect(2.U)
      finish(d)
      write(d, AnsCsrAddress.mstatus, 1 << 13) // FS=Initial
      // An integer-result FP instruction can still set fflags.
      d.io.fflags.valid.poke(true.B)
      d.io.fflags.bits.poke(1.U)
      d.clock.step()
      d.io.fflags.valid.poke(false.B)
      d.io.state.unprivileged.fcsr.expect(1.U)
      drive(d, CSROpType.csrrs, AnsCsrAddress.mstatus, 0, rs1 = 0)
      val status = d.io.result.bits.data(0).peek().litValue
      ((status >> 13) & 3) shouldBe BigInt(3)
      ((status >> 63) & 1) shouldBe BigInt(1)
      finish(d)
    }
  }
  it should "reevaluate immediately after MRET and serialize trap state with a held target response" in {
    test(new AnsCsr()) { d =>
      init(d)
      write(d, AnsCsrAddress.mtvec, 0x8001)
      write(d, AnsCsrAddress.mepc, 0x4562)
      write(d, AnsCsrAddress.mie, 128)
      write(d, AnsCsrAddress.mstatus, 0x880) // MPIE, MPP=S
      // MIE=0
      d.io.platform.mtip.poke(true.B)
      d.io.interrupt.valid.expect(false.B)
      drive(d, CSROpType.mret)
      d.io.state.privilege.expect(1.U)
      d.io.interrupt.valid.expect(true.B)
      d.io.interrupt.bits.cause.expect(AnsTrapCause.MachineTimerInterrupt.U)
      d.io.xretTarget.valid.expect(true.B)
      d.io.xretTarget.bits.target.expect(0x4562.U)
      finish(d)
      d.io.trapRequest.valid.poke(true.B)
      d.io.trapRequest.bits.flushStartRobIdx.poke(8.U)
      d.io.trapRequest.bits.pc.poke(0x4562.U)
      d.io.trapRequest.bits.isInterrupt.poke(true.B)
      d.io.trapRequest.bits.cause.poke(7.U)
      d.io.trapRequest.bits.targetPrivilege.poke(3.U)
      d.io.trapRequest.ready.expect(true.B)
      d.clock.step()
      d.io.trapRequest.valid.poke(false.B)
      d.io.trapResponse.valid.expect(true.B)
      d.io.trapResponse.bits.target.expect(0x801c.U)
      d.io.state.machine.mepc.expect(0x4562.U)
      d.io.state.machine.mcause.expect(((BigInt(1) << 63) | 7).U)
      d.io.state.machine.mtval.expect(0.U)
      d.io.state.privilege.expect(3.U)
      d.clock.step(4)
      d.io.trapResponse.bits.flushStartRobIdx.expect(8.U)
      d.io.trapResponse.bits.target.expect(0x801c.U)
      d.io.trapResponse.ready.poke(true.B)
      d.clock.step()
      d.io.trapResponse.ready.poke(false.B)
      d.io.trapResponse.valid.expect(false.B)
    }
  }
  it should "separate WFI wake from delivery and implement Sstc permissions and unsigned comparison" in {
    test(new AnsCsr()) { d =>
      init(d)
      write(d, AnsCsrAddress.menvcfg, BigInt(1) << 63)
      write(d, AnsCsrAddress.mcounteren, 2)
      write(d, AnsCsrAddress.stimecmp, (BigInt(1) << 63) + 2)
      write(d, AnsCsrAddress.mideleg, 32)
      write(d, AnsCsrAddress.mie, 32)
      write(d, AnsCsrAddress.mstatus, 0x800)
      drive(d, CSROpType.mret)
      finish(d)
      d.io.platform.time.valid.poke(true.B)
      d.io.platform.time.bits.poke(((BigInt(1) << 63) + 1).U)
      d.io.wfiWake.expect(false.B)
      d.io.platform.time.bits.poke(((BigInt(1) << 63) + 2).U)
      d.io.wfiWake.expect(true.B)
      d.io.interrupt.valid.expect(false.B)
      drive(d, CSROpType.wfi)
      d.io.result.bits.exceptionBits.expect(0.U)
      finish(d)
      write(d, AnsCsrAddress.sstatus, 2)
      d.io.interrupt.valid.expect(true.B)
      d.io.interrupt.bits.targetPrivilege.expect(1.U)
      write(d, AnsCsrAddress.stimecmp, (BigInt(1) << 63) + 3)
      d.io.interrupt.valid.expect(false.B)
      drive(d, CSROpType.mret)
      d.io.result.bits.exceptionBits.expect((1 << ExceptionBits.illegalInstruction).U)
      d.io.state.privilege.expect(1.U)
      finish(d)
    }
  }
  it should "map synchronous causes and report raw compressed illegal instructions in tval" in {
    test(new AnsCsr()) { d =>
      init(d)
      write(d, AnsCsrAddress.mtvec, 0x8001)
      d.io.trapRequest.valid.poke(true.B)
      d.io.trapRequest.bits.pc.poke(0x1002.U)
      d.io.trapRequest.bits.cause.poke(AnsTrapCause.IllegalInstruction.U)
      d.io.trapRequest.bits.trapValue.poke(1.U)
      d.clock.step()
      d.io.trapRequest.valid.poke(false.B)
      d.io.state.machine.mcause.expect(2.U)
      d.io.state.machine.mtval.expect(1.U)
      d.io.state.machine.mepc.expect(0x1002.U)
      d.io.trapResponse.bits.target.expect(0x8000.U)
    }
  }
  for (toSupervisor <- Seq(false, true)) {
    it should s"preserve the ECALL PC and return to the software-selected ${if (toSupervisor) "S" else "M"} EPC" in {
      test(new AnsCsr()) { d =>
        init(d)
        // ISA vectors: manual/riscv-spec.html#norm:ecall_ebreak_epc_value and #norm:xret_op.
        write(d, AnsCsrAddress.mtvec, 0x8000)
        write(d, AnsCsrAddress.stvec, 0x9000)
        write(d, AnsCsrAddress.medeleg, if (toSupervisor) 0x100 else 0)
        write(d, AnsCsrAddress.mstatus, 0)
        write(d, AnsCsrAddress.mepc, 0x4000)
        drive(d, CSROpType.mret)
        finish(d)
        val epc         = if (toSupervisor) d.io.state.supervisor.sepc else d.io.state.machine.mepc
        val epcAddress  = if (toSupervisor) AnsCsrAddress.sepc else AnsCsrAddress.mepc
        var expectedEpc = if (toSupervisor) 0 else 0x4000
        for (returnPc <- Seq(0x1000, 0x1004)) {
          d.io.state.privilege.expect(0.U)
          drive(d, CSROpType.ecall)
          d.io.result.bits.exceptionBits.expect((BigInt(1) << ExceptionBits.ecallU).U)
          epc.expect(expectedEpc.U)
          d.io.xretTarget.valid.expect(false.B)
          finish(d)

          d.io.trapRequest.valid.poke(true.B)
          d.io.trapRequest.bits.pc.poke(0x1000.U)
          d.io.trapRequest.bits.cause.poke(8.U)
          d.io.trapRequest.bits.isInterrupt.poke(false.B)
          d.io.trapRequest.ready.expect(true.B)
          d.clock.step()
          d.io.trapRequest.valid.poke(false.B)
          epc.expect(0x1000.U)
          d.io.state.privilege.expect((if (toSupervisor) 1 else 3).U)
          d.io.trapResponse.valid.expect(true.B)
          d.io.trapResponse.bits.target.expect((if (toSupervisor) 0x9000 else 0x8000).U)
          d.io.trapResponse.ready.poke(true.B)
          d.clock.step()
          d.io.trapResponse.ready.poke(false.B)

          if (returnPc != 0x1000) write(d, epcAddress, returnPc)
          drive(d, if (toSupervisor) CSROpType.sret else CSROpType.mret)
          d.io.result.bits.exceptionBits.expect(0.U)
          d.io.xretTarget.valid.expect(true.B)
          d.io.xretTarget.bits.target.expect(returnPc.U)
          epc.expect(returnPc.U)
          d.io.state.privilege.expect(0.U)
          d.clock.step(3)
          d.io.xretTarget.bits.target.expect(returnPc.U)
          epc.expect(returnPc.U)
          finish(d)
          d.io.xretTarget.valid.expect(false.B)
          expectedEpc = returnPc
        }
      }
    }
  }
  it should "respect SRET privilege checks and suppress the retirement increment of a minstret write" in {
    test(new AnsCsr()) { d =>
      init(d)
      write(d, AnsCsrAddress.minstret, 50)
      d.io.retired.poke(1.U)
      d.clock.step()
      d.io.retired.poke(0.U)
      d.io.state.machine.minstret.expect(50.U)
      d.io.retired.poke(2.U)
      d.clock.step()
      d.io.retired.poke(0.U)
      d.io.state.machine.minstret.expect(52.U)
      write(d, AnsCsrAddress.sepc, 0x2002)
      write(d, AnsCsrAddress.mstatus, (BigInt(1) << 22) | 0x120) // TSR, SPP=S, SPIE=1
      drive(d, CSROpType.sret)
      d.io.result.bits.exceptionBits.expect(0.U)
      d.io.xretTarget.valid.expect(true.B)
      d.io.xretTarget.bits.target.expect(0x2002.U)
      d.io.state.privilege.expect(1.U)
      finish(d)
      drive(d, CSROpType.sret)
      d.io.result.bits.exceptionBits.expect((1 << ExceptionBits.illegalInstruction).U)
      d.io.state.privilege.expect(1.U)
      finish(d)
    }
  }
  it should "delegate synchronous traps and preserve the faulting fetch parcel address" in {
    test(new AnsCsr()) { d =>
      init(d)
      write(d, AnsCsrAddress.medeleg, BigInt(1) << AnsTrapCause.InstructionPageFault)

      write(d, AnsCsrAddress.stvec, 0x9001)
      write(d, AnsCsrAddress.mstatus, 0x800)
      drive(d, CSROpType.mret)
      finish(d)
      d.io.trapRequest.valid.poke(true.B)
      d.io.trapRequest.bits.pc.poke(0xffe.U)
      d.io.trapRequest.bits.cause.poke(AnsTrapCause.InstructionPageFault.U)
      d.io.trapRequest.bits.trapValue.poke(0x1000.U)
      d.clock.step()
      d.io.trapRequest.valid.poke(false.B)
      d.io.state.supervisor.scause.expect(AnsTrapCause.InstructionPageFault.U)

      d.io.state.supervisor.stval.expect(0x1000.U)
      d.io.state.supervisor.sepc.expect(0xffe.U)
      d.io.trapResponse.bits.target.expect(0x9000.U)
    }
  }

  it should "read supervisor and floating-point CSR aliases from their single backing values" in {
    test(new AnsCsr()) { d =>
      init(d)
      val rawStatus =
        (BigInt(1) << AnsCsrField.Mstatus.MIE) |
          (BigInt(1) << AnsCsrField.Mstatus.SIE) |
          (BigInt(1) << AnsCsrField.Mstatus.SPIE) |
          (BigInt(3) << AnsCsrField.Mstatus.FS_LO) |
          (BigInt(1) << AnsCsrField.Mstatus.SUM)
      write(d, AnsCsrAddress.mstatus, rawStatus)
      drive(d, CSROpType.csrrs, AnsCsrAddress.sstatus, 0, rs1 = 0)
      val sstatus   = rawStatus | (BigInt(2) << AnsCsrField.Mstatus.UXL_LO) |
        (BigInt(2) << AnsCsrField.Mstatus.SXL_LO) | (BigInt(1) << AnsCsrField.Mstatus.SD)
      d.io.result.bits.data(0).expect((sstatus & AnsCsrField.Mstatus.SupervisorReadMask).U)
      finish(d)

      val delegated =
        (BigInt(1) << AnsCsrField.Interrupt.SSIP) |
          (BigInt(1) << AnsCsrField.Interrupt.STIP) |
          (BigInt(1) << AnsCsrField.Interrupt.SEIP)
      write(d, AnsCsrAddress.mideleg, delegated)
      write(d, AnsCsrAddress.mie, delegated | (BigInt(1) << AnsCsrField.Interrupt.MSIP))
      drive(d, CSROpType.csrrs, AnsCsrAddress.sie, 0, rs1 = 0)
      d.io.result.bits.data(0).expect(delegated.U)
      finish(d)

      write(
        d,
        AnsCsrAddress.mip,
        (BigInt(1) << AnsCsrField.Interrupt.SSIP) |
          (BigInt(1) << AnsCsrField.Interrupt.SEIP),
      )
      drive(d, CSROpType.csrrs, AnsCsrAddress.sip, 0, rs1 = 0)
      d.io.result.bits
        .data(0)
        .expect(
          ((BigInt(1) << AnsCsrField.Interrupt.SSIP) |
            (BigInt(1) << AnsCsrField.Interrupt.SEIP)).U
        )
      finish(d)

      write(d, AnsCsrAddress.fcsr, 0xa5)
      drive(d, CSROpType.csrrs, AnsCsrAddress.fflags, 0, rs1 = 0)
      d.io.result.bits.data(0).expect(5.U)
      finish(d)
      drive(d, CSROpType.csrrs, AnsCsrAddress.frm, 0, rs1    = 0)
      d.io.result.bits.data(0).expect(5.U)
      finish(d)
    }
  }

  // Protocol and collision tests; these are deliberately not derived from the CSR catalog.
  it should "merge FRM writes with retired flags and retain explicit-write precedence on the same field" in {
    test(new AnsCsr()) { d =>
      init(d)
      write(d, 0x300, 0x2000)
      write(d, 0x003, 0x21)
      d.io.fflags.valid.poke(true.B)
      d.io.fflags.bits.poke(8.U)
      drive(d, CSROpType.csrrw, 0x002, 2)
      d.io.fflags.valid.poke(false.B)
      d.io.state.unprivileged.fcsr.expect(0x49.U)
      finish(d)
      d.io.fflags.valid.poke(true.B)
      d.io.fflags.bits.poke(16.U)
      drive(d, CSROpType.csrrw, 0x001, 2)
      d.io.fflags.valid.poke(false.B)
      d.io.state.unprivileged.fcsr.expect(0x42.U)
      finish(d)
      d.io.dirtyFs.poke(true.B)
      drive(d, CSROpType.csrrw, 0x100, 0x2000)
      d.io.dirtyFs.poke(false.B)
      ((d.io.state.machine.mstatus.peek().litValue >> 13) & 3) shouldBe BigInt(1)
      finish(d)
    }
  }
  it should "merge retired FP state with MRET SRET and both trap entries" in {
    test(new AnsCsr()) { d =>
      init(d)
      write(d, 0x305, 0x8001)
      write(d, 0x105, 0x9001)
      write(d, 0x302, BigInt(1) << 12)
      write(d, 0x341, 0x1002)
      write(d, 0x141, 0x2002)
      write(d, 0x300, 0x2880) // FS Initial, MPP S, MPIE.
      d.io.dirtyFs.poke(true.B)
      drive(d, CSROpType.mret)
      d.io.dirtyFs.poke(false.B)
      ((d.io.state.machine.mstatus.peek().litValue >> 13) & 3) shouldBe BigInt(3)
      finish(d)
      write(d, 0x100, 0x2120) // FS Initial, SPP S, SPIE.
      d.io.dirtyFs.poke(true.B)
      drive(d, CSROpType.sret)
      d.io.dirtyFs.poke(false.B)
      ((d.io.state.machine.mstatus.peek().litValue >> 13) & 3) shouldBe BigInt(3)
      finish(d)
      for ((cause, priv, target) <- Seq((12, 1, 0x9000), (2, 3, 0x8000))) {
        write(d, 0x100, 0x2000)
        d.io.fflags.valid.poke(true.B)
        d.io.fflags.bits.poke(4.U)
        d.io.trapRequest.valid.poke(true.B)
        d.io.trapRequest.bits.pc.poke(0x2222.U)
        d.io.trapRequest.bits.cause.poke(cause.U)
        d.io.trapRequest.bits.trapValue.poke(0x3333.U)
        d.io.trapRequest.ready.expect(true.B)
        d.clock.step()
        d.io.trapRequest.valid.poke(false.B)
        d.io.fflags.valid.poke(false.B)
        d.io.state.privilege.expect(priv.U)
        d.io.trapResponse.bits.target.expect(target.U)
        ((d.io.state.machine.mstatus.peek().litValue >> 13) & 3) shouldBe BigInt(3)
        d.io.state.unprivileged.fcsr.expect(4.U)
        d.io.trapResponse.ready.poke(true.B)
        d.clock.step()
        d.io.trapResponse.ready.poke(false.B)
      }
    }
  }
  it should "accept each RMW and trap exactly once for zero short and long response stalls" in {
    test(new AnsCsr()) { d =>
      init(d)
      write(d, 0x305, 0x8001)
      for (stall <- Seq(0, 1, 6, 16)) {
        write(d, 0x300, 8)
        write(d, 0x304, 128)
        d.io.platform.mtip.poke(true.B)
        drive(d, CSROpType.csrrc, 0x304, 128)
        d.io.interrupt.valid.expect(false.B)
        if (stall > 0) d.clock.step(stall)
        d.io.state.machine.mie.expect(0.U)
        finish(d)
        d.io.trapRequest.valid.poke(true.B)
        d.io.trapRequest.bits.isInterrupt.poke(true.B)
        d.io.trapRequest.bits.targetPrivilege.poke(3.U)
        d.io.trapRequest.bits.cause.poke(7.U)
        d.io.trapRequest.bits.pc.poke((0x1000 + stall * 4).U)
        d.io.trapRequest.bits.flushStartRobIdx.poke(stall.U)
        d.clock.step()
        d.io.trapRequest.valid.poke(false.B)
        d.io.platform.mtip.poke(false.B)
        // Changing incoming bits cannot alter an already accepted transaction.
        d.io.trapRequest.bits.pc.poke(0xdead.U)
        d.io.trapRequest.bits.cause.poke(11.U)
        if (stall > 0) d.clock.step(stall)
        d.io.trapResponse.valid.expect(true.B)
        d.io.trapResponse.bits.target.expect(0x801c.U)
        d.io.trapResponse.bits.flushStartRobIdx.expect(stall.U)
        d.io.state.machine.mepc.expect((0x1000 + stall * 4).U)
        ((d.io.state.machine.mstatus.peek().litValue >> 7) & 1) shouldBe BigInt(1)
        d.io.trapResponse.ready.poke(true.B)
        d.clock.step()
        d.io.trapResponse.ready.poke(false.B)
      }
    }
  }

}
