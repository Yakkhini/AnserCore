package ansercore.backend.exu.csr

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.issue.IssueTestUtils.zero

/** Golden event expectations from manual/riscv-spec.html#sec:mstatus, not from implementation helpers. */
class AnsCsrEventsSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  import AnsCsrLayouts.Status
  behavior of "Independent CSR events"
  it should "restore M privilege and interrupt stack while clearing MPRV only on lower returns" in {
    test(new AnsCsrMretEvent(64)) { d =>
      zero(d.io.status)
      d.io.valid.poke(false.B)
      d.io.epc.poke(0x8022.U)
      for {
        priv <- Seq(0, 1, 3)
        pie  <- Seq(0, 1)
        mprv <- Seq(0, 1)
      } {
        d.io.valid.poke(true.B)
        d.io.status(Status.MPP).poke(priv.U)
        d.io.status(Status.MPIE).poke(pie.U)
        d.io.status(Status.MPRV).poke(mprv.U)
        d.io.out.privilege.bits.expect(priv.U)
        d.io.out.target.bits.expect(0x8022.U)
        d.io.out.status(Status.MIE).bits.expect(pie.U)
        d.io.out.status(Status.MPIE).bits.expect(1.U)
        d.io.out.status(Status.MPP).bits.expect(0.U)
        d.io.out.status(Status.MPRV).bits.expect((if (priv == 3) mprv else 0).U)
        d.io.valid.poke(false.B)
        d.io.out.privilege.valid.expect(false.B)
        d.io.out.status.fields.foreach(f => d.io.out.status(f).valid.expect(false.B))
      }
    }
  }
  it should "restore S privilege stack and clear MPRV for SRET" in {
    test(new AnsCsrSretEvent(64)) { d =>
      zero(d.io.status)
      d.io.epc.poke(0x1232.U)
      d.io.valid.poke(true.B)
      for {
        priv <- 0 to 1
        pie  <- 0 to 1
      } {
        d.io.status(Status.SPP).poke(priv.U)
        d.io.status(Status.SPIE).poke(pie.U)
        d.io.out.privilege.bits.expect(priv.U)
        d.io.out.status(Status.SIE).bits.expect(pie.U)
        d.io.out.status(Status.SPIE).bits.expect(1.U)
        d.io.out.status(Status.SPP).bits.expect(0.U)
        d.io.out.status(Status.MPRV).bits.expect(0.U)
        d.io.out.target.bits.expect(0x1232.U)
      }
    }
  }
  for (machine <- Seq(true, false)) {
    it should s"save the ${if (machine) "M" else "S"} trap context without owning architectural state" in {
      test(new AnsCsrTrapEntryEvent(machine, 64)) { d =>
        zero(d.io.registers)
        d.io.valid.poke(true.B)
        d.io.target.poke(0x9000.U)
        d.io.registers.epc.poke(0xffe.U)
        d.io.registers.tval.poke(0x1000.U)
        d.io.registers.cause.poke(12.U)
        for {
          priv    <- if (machine) Seq(0, 1, 3) else Seq(0, 1)
          enabled <- Seq(false, true)
        } {
          d.io.privilege.poke(priv.U)
          d.io.enabled.poke(enabled.B)
          d.io.out.privilege.bits.expect((if (machine) 3 else 1).U)
          d.io.out.status(if (machine) Status.MPIE else Status.SPIE).bits.expect((if (enabled) 1 else 0).U)
          d.io.out.status(if (machine) Status.MIE else Status.SIE).bits.expect(0.U)
          d.io.out.status(if (machine) Status.MPP else Status.SPP).bits.expect(priv.U)
          d.io.out.registers.bits.epc.expect(0xffe.U)
          d.io.out.registers.bits.tval.expect(0x1000.U)
        }
        d.io.valid.poke(false.B)
        d.io.out.registers.valid.expect(false.B)
      }
    }
  }
}
