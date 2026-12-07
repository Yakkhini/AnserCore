package ansercore.backend.datapath

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import ansercore.backend.issue.IssueTestUtils.zero

class AnsWbFuBusyTableSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "AnsWbFuBusyTable"

  it should "merge both shared fixed integer write ports" in {
    test(new AnsWbFuBusyTable()) { dut =>
      zero(dut.io.write)

      // IntWB2 merges reservations from ALU2(exu4) and MUL1(exu3).
      dut.io.write(4).intWbBusyTable.poke(2.U)
      dut.io.write(3).intWbBusyTable.poke(8.U)
      dut.io.read(4).intWbBusyTable.expect(10.U)
      dut.io.read(3).intWbBusyTable.expect(10.U)

      // IntWB0 requires no central merging.
      dut.io.write(0).intWbBusyTable.poke(8.U)
      dut.io.read(0).intWbBusyTable.expect(0.U)
      // IntWB1 merges ALU1/MUL0/FEX0; maximum fixed latency 3 requires four reservation bits.
      dut.io.write(6).intWbBusyTable.poke(4.U)
      dut.io.read(6).intWbBusyTable.expect(4.U)
      dut.io.read(1).intWbBusyTable.expect(4.U)
      dut.io.read(2).intWbBusyTable.expect(4.U)
      dut.io.write(6).fpWbBusyTable.poke(4.U)
      dut.io.read(6).fpWbBusyTable.expect(0.U)
    }
  }
}
