package ansercore.backend

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.issue.IssueTestUtils.zero

/** Real CSR instructions traverse Decode, Rename, Issue, DataPath, CSR, WB and ROB. */
class AnsCsrBackendSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "Backend CSR/interrupt execution"
  it should "trap immediately after MRET and return once without retiring the younger instruction" in {
    test(new AnsBackend()).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      d.io.in.foreach { x => x.valid.poke(false.B); zero(x.bits) }
      zero(d.io.platform); zero(d.io.bootPc)
      zero(d.io.mem.feedback); zero(d.io.mem.loadWakeup); zero(d.io.mem.loadCancel)
      zero(d.io.mem.loadResult); zero(d.io.mem.completion); zero(d.io.mem.release)
      d.io.mem.commit.mmioBusy.poke(false.B); d.io.mem.request.foreach(_.ready.poke(false.B))
      d.io.mem.nonSpecRequest.valid.poke(false.B); zero(d.io.mem.nonSpecRequest.bits); zero(d.io.mem.nonSpecDone)
      d.io.mem.maintenanceResponse.valid.poke(false.B); zero(d.io.mem.maintenanceResponse.bits)
      d.io.mem.maintenanceRequest.ready.poke(false.B)
      d.reset.poke(true.B); d.clock.step(2); d.reset.poke(false.B); d.clock.step(4)
      d.io.bootPc.valid.poke(true.B); d.io.bootPc.bits.poke(0x1000.U); d.clock.step(); d.io.bootPc.valid.poke(false.B)
      def addi(rd: Int, value: Int): BigInt                            = (BigInt(value & 0xfff) << 20) | (rd << 7) | 0x13
      def csr(addr: Int, rs: Int, rd: Int = 0, funct: Int = 1): BigInt =
        (BigInt(addr) << 20) | (rs << 15) | (funct << 12) | (rd << 7) | 0x73
      var retiredTotal                                                 = 0
      def execute(
        instruction:    BigInt,
        pc:             Int,
        expectedTarget: Option[Int] = None,
        interrupt:      Boolean     = false,
        younger:        Boolean     = false,
      ): Unit                                                          = {
        d.io.in.foreach(_.valid.poke(false.B))
        zero(d.io.in(0).bits)
        d.io.in(0).bits.instr.poke(instruction.U); d.io.in(0).bits.pc.poke(pc.U);
        d.io.in(0).bits.ftqPtr.value.poke(((pc >> 4) & 63).U);
        d.io.in(0).bits.ftqPtr.flag.poke((((pc >> 10) & 1) != 0).B); d.io.in(0).bits.ftqOffset.poke(((pc & 15) / 2).U)
        d.io.in(0).valid.poke(true.B)
        if (younger) {
          zero(d.io.in(1).bits); d.io.in(1).valid.poke(true.B)
          d.io.in(1).bits.instr.poke(addi(5, 99).U); d.io.in(1).bits.pc.poke((pc + 4).U);
          d.io.in(1).bits.ftqPtr.value.poke((((pc + 4) >> 4) & 63).U);
          d.io.in(1).bits.ftqPtr.flag.poke(((((pc + 4) >> 10) & 1) != 0).B);
          d.io.in(1).bits.ftqOffset.poke((((pc + 4) & 15) / 2).U)
        }
        var n         = 0
        while (!d.io.in(0).ready.peek().litToBoolean && n < 100) { d.clock.step(); n += 1 }
        n should be < 100
        d.clock.step(); d.io.in.foreach(_.valid.poke(false.B))
        var retired   = 0
        var redirects = 0
        var cycles    = 0
        while (
          (retired == 0 || d.io.debug.rob.recovering.peek().litToBoolean ||
            d.io.debug.rob.occupancy.peek().litValue != 0 || cycles < 3) && cycles < 200
        ) {
          for (
            (valid, info) <- d.io.debug.robCommits.commitValid.zip(d.io.debug.robCommits.info)
            if valid.peek().litToBoolean
          ) retired += info.retireCount.peek().litValue.toInt
          if (d.io.frontendRedirect.valid.peek().litToBoolean) {
            redirects += 1
            expectedTarget should not be empty
            d.io.frontendRedirect.bits.target.expect(expectedTarget.get.U)
            d.io.frontendRedirect.bits.isInterrupt.expect(interrupt.B)
          }
          d.clock.step(); cycles += 1
        }
        cycles should be < 200
        retired shouldBe 1
        redirects shouldBe expectedTarget.size
        retiredTotal += retired
      }
      execute(addi(1, 0x400), 0x1000)
      execute(csr(0x305, 1), 0x1004)
      execute(addi(1, 128), 0x1008)
      execute(csr(0x304, 1), 0x100c)
      execute(csr(0x300, 1), 0x1010, Some(0x1014)) // MPIE=1, MIE=0, MPP=U
      execute(addi(1, 0x700), 0x1014)
      execute(csr(0x341, 1), 0x1018)
      d.io.platform.mtip.poke(true.B)
      execute(BigInt("30200073", 16), 0x101c, Some(0x400), interrupt = true, younger = true)
      d.io.debug.csr.mepc.expect(0x700.U)
      d.io.debug.csr.mcause.expect(((BigInt(1) << 63) | 7).U)
      d.io.debug.csr.privilege.expect(3.U)
      d.io.platform.mtip.poke(false.B)
      execute(csr(0x341, 0, 2, 2), 0x400) // csrrs x2,mepc,x0
      execute(csr(0x340, 2), 0x404)       // verify WB -> PRF -> CSR operand
      d.io.debug.csr.mscratch.expect(0x700.U)
      execute(BigInt("30200073", 16), 0x408, Some(0x700))
      d.io.debug.csr.privilege.expect(0.U)
      d.io.debug.csr.minstret.expect(retiredTotal.U)
    }
  }
}
