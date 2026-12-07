package ansercore.backend.datapath

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero

class AnsBypassNetworkSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "AnsBypassNetwork"

  it should "select every data source and align bypass valid with its data" in {
    test(new AnsBypassNetwork(BundleParams(enableRegCache = true))) { dut =>
      dut.io.frm.poke(0.U); dut.io.uncertainToExu.foreach(_.ready.poke(true.B))
      dut.reset.poke(true.B)
      dut.clock.step()
      dut.reset.poke(false.B)

      val in  = dut.io.fromDataPath(0)
      val out = dut.io.toExu(0)

      zero(in.bits)
      in.valid.poke(true.B)
      out.ready.poke(true.B)
      in.bits.src(0).poke(11.U)
      in.bits.imm.poke(5.U)
      in.bits.immType.poke(ImmType.z.U)
      in.bits.exuSources(0).poke(2.U) // Producer exuIdx is 1.
      dut.io.rcData.get(0)(0).poke(22.U)

      dut.io.fromExu.foreach { exu =>
        exu.valid.poke(false.B)
        exu.bits.poke(0.U)
      }

      out.valid.expect(true.B)
      in.ready.expect(true.B)

      in.bits.dataSources(0).poke(DataSource.registerFile.U)
      out.bits.src.get(0).expect(11.U)

      in.bits.dataSources(0).poke(DataSource.regCache.U)
      out.bits.src.get(0).expect(22.U)

      in.bits.dataSources(0).poke(DataSource.immediate.U)
      out.bits.src.get(0).expect(5.U)

      in.bits.dataSources(0).poke(DataSource.zero.U)
      out.bits.src.get(0).expect(0.U)

      // forward reads the producer's combinational output in the same cycle.
      dut.io.fromExu(1).valid.poke(true.B)
      dut.io.fromExu(1).bits.poke(33.U)
      in.bits.dataSources(0).poke(DataSource.forward.U)
      out.bits.src.get(0).expect(33.U)

      // bypass registers 33 for one cycle.
      in.bits.dataSources(0).poke(DataSource.registerFile.U)
      dut.clock.step()
      dut.io.fromExu(1).valid.poke(false.B)
      in.bits.dataSources(0).poke(DataSource.bypass.U)
      out.bits.src.get(0).expect(33.U)
    }
  }
  it should "lower AUIPC into ordinary ALU operands on every ALU lane" in {
    test(new AnsBypassNetwork()) { d =>
      d.io.frm.poke(0.U); d.io.uncertainToExu.foreach(_.ready.poke(true.B))
      d.io.fromDataPath.foreach { x => x.valid.poke(false.B); zero(x.bits) }
      d.io.toExu.foreach(_.ready.poke(true.B)); zero(d.io.fromExu)
      for (lane <- Seq(0, 2, 4)) {
        val in = d.io.fromDataPath(lane)
        in.valid.poke(true.B); in.bits.fuType.poke(FuType.alu.U)
        in.bits.instr.poke(0x17.U); in.bits.pc.poke(0x12345678.U)
        in.bits.imm.poke(0xfffff.U); in.bits.immType.poke(ImmType.u.U)
        in.bits.dataSources.foreach(_.poke(DataSource.zero.U))
        d.io.toExu(lane).bits.src.get(0).expect(0x12345678.U)
        d.io.toExu(lane).bits.src.get(1).expect(BigInt("fffffffffffff000", 16).U)
      }
    }
  }

}
