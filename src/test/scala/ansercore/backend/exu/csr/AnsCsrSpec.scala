package ansercore.backend.exu.csr

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero

class AnsCsrSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private def init(d: AnsCsr): Unit                                                                         = {
    zero(d.io.serialConsumed)
    zero(d.io.exec.bits); d.io.exec.valid.poke(false.B); d.io.result.ready.poke(false.B)
    zero(d.io.platform); zero(d.io.trap.bits); d.io.trap.valid.poke(false.B)
    d.io.target.ready.poke(false.B); d.io.head.valid.poke(true.B); d.io.head.bits.poke(7.U)
    zero(d.io.fflags); d.io.dirtyFs.poke(false.B); d.io.retired.poke(0.U)
    d.clock.step()
  }
  private def drive(d: AnsCsr, op: UInt, addr: Int = 0, value: BigInt = 0, rs1: Int = 1, rd: Int = 1): Unit = {
    zero(d.io.exec.bits)
    val in = d.io.exec.bits
    in.op.get.poke(op); in.robIdx.poke(7.U)
    in.rs1.get.poke(value.U); in.wen.get.poke((rd != 0).B)
    in.raw.get.poke(((BigInt(addr) << 20) | (rs1 << 15) | (rd << 7) | 0x73).U)
    d.io.exec.valid.poke(true.B); d.io.exec.ready.expect(true.B)
    d.clock.step(); d.io.exec.valid.poke(false.B); d.io.result.valid.expect(true.B)
  }
  private def finish(d: AnsCsr): Unit                                                                       = {
    d.io.result.ready.poke(true.B); d.clock.step(); d.io.result.ready.poke(false.B)
    if (d.io.serialPc.valid.peek().litToBoolean) {
      d.io.serialConsumed.valid.poke(true.B)
      d.io.serialConsumed.bits.poke(d.io.serialPc.bits.robIdx.peek())
      d.clock.step(); d.io.serialConsumed.valid.poke(false.B)
    }
  }
  private def write(d: AnsCsr, addr: Int, value: BigInt): Unit                                              = {
    drive(d, CSROpType.csrrw, addr, value)
    d.io.result.bits.exceptionBits.expect(0.U); finish(d)
  }
  behavior of "AnsCsr"
  it should "refetch only the conservative CSR classes while preserving all six access forms" in {
    test(new AnsCsr()) { d =>
      init(d)
      // Independent expectations: do not derive the test oracle from AnsCsrWritePolicy.
      val noRefetch = Seq(0x340, 0x140, 0x341, 0x141, 0x342, 0x142, 0x343, 0x143, 0x305, 0x105, 0x302, 0xb00, 0xb02,
        0x320, 0x306, 0x106, 0x304, 0x104, 0x344, 0x144, 0x303, 0x30a, 0x14d)
      for (addr <- noRefetch) {
        drive(d, CSROpType.csrrw, addr, 0)
        withClue(s"CSR 0x${addr.toHexString}: ") {
          d.io.result.bits.exceptionBits.expect(0.U)
          d.io.result.bits.commitSelfFlush.expect(false.B)
          d.clock.step(2); d.io.result.valid.expect(true.B)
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
        write(d, 0x340, 32)
        drive(d, op, 0x340, 15, rs1 = 3)
        d.io.result.bits.data(0).expect(32.U); d.io.state.mscratch.expect(expected.U)
        d.io.result.bits.commitSelfFlush.expect(false.B); finish(d)
      }
      for (addr <- Seq(0x300, 0x100, 0x001, 0x002, 0x003, 0x301)) {
        drive(d, CSROpType.csrrw, addr, if (addr == 0x300 || addr == 0x100) 1 << 13 else 0)
        d.io.result.bits.exceptionBits.expect(0.U)
        d.io.result.bits.commitSelfFlush.expect(true.B); finish(d)
      }
      for (op <- Seq(CSROpType.csrrs, CSROpType.csrrc, CSROpType.csrrsi, CSROpType.csrrci)) {
        drive(d, op, 0x300, 0, rs1 = 0)
        d.io.result.bits.commitSelfFlush.expect(false.B); finish(d)
      }
      for (addr <- Seq(0x777, 0xf14)) {
        drive(d, CSROpType.csrrw, addr, 1)
        d.io.result.bits.exceptionBits.expect((1 << ExceptionBits.illegalInstruction).U)
        d.io.result.bits.commitSelfFlush.expect(false.B); finish(d)
      }
    }
  }

  it should "reevaluate enables pending bits and delegation before releasing the CSR result" in {
    test(new AnsCsr()) { d =>
      init(d)
      def update(addr: Int, value: BigInt, pending: Boolean): Unit = {
        drive(d, CSROpType.csrrw, addr, value)
        d.io.result.bits.exceptionBits.expect(0.U); d.io.result.bits.commitSelfFlush.expect(false.B)
        d.io.interrupt.valid.expect(pending.B)
        d.clock.step(2); d.io.interrupt.valid.expect(pending.B); finish(d)
      }
      write(d, 0x300, 8)       // MIE=1; no source enabled yet.
      d.io.platform.mtip.poke(true.B)
      update(0x304, 128, true); d.io.interrupt.bits.cause.expect(7.U)
      update(0x304, 128, true) // An unchanged write still evaluates the current pending source.
      update(0x304, 0, false)
      d.io.platform.mtip.poke(false.B)
      update(0x304, 2, false)
      update(0x344, 2, true); d.io.interrupt.bits.cause.expect(1.U)
      update(0x344, 0, false)
      update(0x344, 2, true)
      update(0x303, 2, false)  // Delegated SSIP is masked while running in M.
      update(0x303, 0, true)
      update(0x303, 2, false)
      update(0x104, 0, false)
      write(d, 0x300, 0x802)   // MPP=S, SIE=1.
      drive(d, CSROpType.mret); d.io.result.bits.commitSelfFlush.expect(true.B); finish(d)
      d.io.state.privilege.expect(1.U)
      update(0x104, 2, true); d.io.interrupt.bits.targetPrivilege.expect(1.U)
      update(0x144, 0, false)
      update(0x144, 2, true)
      update(0x104, 0, false)
    }
  }

  it should "reevaluate Sstc writes without requiring refetch" in {
    test(new AnsCsr()) { d =>
      init(d); write(d, 0x300, 8); write(d, 0x304, 32)
      d.io.platform.time.valid.poke(true.B); d.io.platform.time.bits.poke(100.U)
      def update(addr: Int, value: BigInt, pending: Boolean): Unit = {
        drive(d, CSROpType.csrrw, addr, value)
        d.io.result.bits.exceptionBits.expect(0.U); d.io.result.bits.commitSelfFlush.expect(false.B)
        d.io.interrupt.valid.expect(pending.B); finish(d)
      }
      update(0x14d, 50, false) // STCE=0 still selects software STIP.
      update(0x30a, BigInt(1) << 63, true)
      d.io.interrupt.bits.cause.expect(5.U)
      update(0x14d, 101, false)
      update(0x14d, 100, true)
      update(0x30a, 0, false)
    }
  }

  it should "execute CSR RMW once under backpressure and distinguish x0 from a zero-valued register" in {
    test(new AnsCsr()) { d =>
      init(d)
      drive(d, CSROpType.csrrw, 0x340, 0x51)
      d.io.result.bits.data(0).expect(0.U); d.io.state.mscratch.expect(0x51.U)
      d.clock.step(4); d.io.result.valid.expect(true.B); d.io.state.mscratch.expect(0x51.U)
      finish(d)
      drive(d, CSROpType.csrrs, 0x340, 0, rs1    = 0)
      d.io.result.bits.data(0).expect(0x51.U); d.io.result.bits.commitSelfFlush.expect(false.B); finish(d)
      drive(d, CSROpType.csrrs, 0xf14, 0, rs1    = 1)
      d.io.result.bits.exceptionBits.expect((1 << ExceptionBits.illegalInstruction).U); finish(d)
      drive(d, CSROpType.csrrs, 0xf14, 0, rs1    = 0)
      d.io.result.bits.exceptionBits.expect(0.U); finish(d)
      drive(d, CSROpType.csrrwi, 0x340, 999, rs1 = 17)
      d.io.state.mscratch.expect(17.U); finish(d)
      drive(d, CSROpType.csrrci, 0x340, 999, rs1 = 1)
      d.io.result.bits.data(0).expect(17.U); d.io.state.mscratch.expect(16.U); finish(d)
      drive(d, CSROpType.csrrw, 0x777, 1)
      d.io.result.bits.exceptionBits.expect((1 << ExceptionBits.illegalInstruction).U); finish(d)
      d.io.platform.seip.poke(true.B)
      drive(d, CSROpType.csrrs, 0x344, 2, rs1    = 1)
      d.io.result.bits.data(0).expect(512.U); finish(d)
      d.io.platform.seip.poke(false.B)
      drive(d, CSROpType.csrrs, 0x344, 0, rs1    = 0)
      d.io.result.bits.data(0).expect(2.U); finish(d)
      write(d, 0x300, 1 << 13) // FS=Initial; an integer-result FP instruction can still set fflags.
      d.io.fflags.valid.poke(true.B); d.io.fflags.bits.poke(1.U)
      d.clock.step(); d.io.fflags.valid.poke(false.B)
      d.io.state.fcsr.expect(1.U)
      drive(d, CSROpType.csrrs, 0x300, 0, rs1 = 0)
      val status = d.io.result.bits.data(0).peek().litValue
      ((status >> 13) & 3) shouldBe BigInt(3)
      ((status >> 63) & 1) shouldBe BigInt(1)
      finish(d)
    }
  }
  it should "reevaluate immediately after MRET and serialize trap state with a held target response" in {
    test(new AnsCsr()) { d =>
      init(d)
      write(d, 0x305, 0x8001); write(d, 0x341, 0x4562)
      write(d, 0x304, 128); write(d, 0x300, 0x880) // MPIE, MPP=S; MIE=0
      d.io.platform.mtip.poke(true.B); d.io.interrupt.valid.expect(false.B)
      drive(d, CSROpType.mret)
      d.io.state.privilege.expect(1.U)
      d.io.interrupt.valid.expect(true.B); d.io.interrupt.bits.cause.expect(7.U)
      d.io.serialPc.valid.expect(true.B); d.io.serialPc.bits.target.expect(0x4562.U)
      finish(d)
      d.io.trap.valid.poke(true.B); d.io.trap.bits.cut.poke(8.U); d.io.trap.bits.pc.poke(0x4562.U)
      d.io.trap.bits.isInterrupt.poke(true.B); d.io.trap.bits.cause.poke(7.U)
      d.io.trap.bits.targetPrivilege.poke(3.U); d.io.trap.ready.expect(true.B)
      d.clock.step(); d.io.trap.valid.poke(false.B)
      d.io.target.valid.expect(true.B); d.io.target.bits.target.expect(0x801c.U)
      d.io.state.mepc.expect(0x4562.U); d.io.state.mcause.expect(((BigInt(1) << 63) | 7).U)
      d.io.state.mtval.expect(0.U); d.io.state.privilege.expect(3.U)
      d.clock.step(4); d.io.target.bits.cut.expect(8.U); d.io.target.bits.target.expect(0x801c.U)
      d.io.target.ready.poke(true.B); d.clock.step(); d.io.target.ready.poke(false.B)
      d.io.target.valid.expect(false.B)
    }
  }
  it should "separate WFI wake from delivery and implement Sstc permissions and unsigned comparison" in {
    test(new AnsCsr()) { d =>
      init(d)
      write(d, 0x30a, BigInt(1) << 63); write(d, 0x306, 2)
      write(d, 0x14d, (BigInt(1) << 63) + 2)
      write(d, 0x303, 32); write(d, 0x304, 32); write(d, 0x300, 0x800)
      drive(d, CSROpType.mret); finish(d)
      d.io.platform.time.valid.poke(true.B); d.io.platform.time.bits.poke(((BigInt(1) << 63) + 1).U)
      d.io.wfiWake.expect(false.B)
      d.io.platform.time.bits.poke(((BigInt(1) << 63) + 2).U)
      d.io.wfiWake.expect(true.B); d.io.interrupt.valid.expect(false.B)
      drive(d, CSROpType.wfi); d.io.result.bits.exceptionBits.expect(0.U); finish(d)
      write(d, 0x100, 2)
      d.io.interrupt.valid.expect(true.B); d.io.interrupt.bits.targetPrivilege.expect(1.U)
      write(d, 0x14d, (BigInt(1) << 63) + 3)
      d.io.interrupt.valid.expect(false.B)
      drive(d, CSROpType.mret)
      d.io.result.bits.exceptionBits.expect((1 << ExceptionBits.illegalInstruction).U)
      d.io.state.privilege.expect(1.U); finish(d)
    }
  }
  it should "map synchronous causes and report raw compressed illegal instructions in tval" in {
    test(new AnsCsr()) { d =>
      init(d); write(d, 0x305, 0x8001)
      d.io.trap.valid.poke(true.B); d.io.trap.bits.pc.poke(0x1002.U)
      d.io.trap.bits.cause.poke(2.U)
      d.io.trap.bits.trapValue.poke(1.U)
      d.clock.step(); d.io.trap.valid.poke(false.B)
      d.io.state.mcause.expect(2.U); d.io.state.mtval.expect(1.U)
      d.io.state.mepc.expect(0x1002.U); d.io.target.bits.target.expect(0x8000.U)
    }
  }
  it should "respect SRET privilege checks and suppress the retirement increment of a minstret write" in {
    test(new AnsCsr()) { d =>
      init(d)
      write(d, 0xb02, 50)
      d.io.retired.poke(1.U); d.clock.step(); d.io.retired.poke(0.U)
      d.io.state.minstret.expect(50.U)
      d.io.retired.poke(2.U); d.clock.step(); d.io.retired.poke(0.U)
      d.io.state.minstret.expect(52.U)
      write(d, 0x141, 0x2002)
      write(d, 0x300, (BigInt(1) << 22) | 0x120) // TSR, SPP=S, SPIE=1
      drive(d, CSROpType.sret)
      d.io.result.bits.exceptionBits.expect(0.U)
      d.io.serialPc.valid.expect(true.B); d.io.serialPc.bits.target.expect(0x2002.U)
      d.io.state.privilege.expect(1.U); finish(d)
      drive(d, CSROpType.sret)
      d.io.result.bits.exceptionBits.expect((1 << ExceptionBits.illegalInstruction).U)
      d.io.state.privilege.expect(1.U); finish(d)
    }
  }
  it should "delegate synchronous traps and preserve the faulting fetch parcel address" in {
    test(new AnsCsr()) { d =>
      init(d)
      write(d, 0x302, BigInt(1) << 12); write(d, 0x105, 0x9001)
      write(d, 0x300, 0x800); drive(d, CSROpType.mret); finish(d)
      d.io.trap.valid.poke(true.B); d.io.trap.bits.pc.poke(0xffe.U)
      d.io.trap.bits.cause.poke(12.U)
      d.io.trap.bits.trapValue.poke(0x1000.U)
      d.clock.step(); d.io.trap.valid.poke(false.B)
      d.io.state.scause.expect(12.U); d.io.state.stval.expect(0x1000.U)
      d.io.state.sepc.expect(0xffe.U); d.io.target.bits.target.expect(0x9000.U)
    }
  }

}
