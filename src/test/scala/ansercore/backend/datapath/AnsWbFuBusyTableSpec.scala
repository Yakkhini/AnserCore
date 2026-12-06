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

      // IntWB2：ALU2（exu4）与 MUL1（exu3）共享，中央按位合并其预约。
      dut.io.write(4).intWbBusyTable.poke(2.U)
      dut.io.write(3).intWbBusyTable.poke(8.U)
      dut.io.read(4).intWbBusyTable.expect(10.U)
      dut.io.read(3).intWbBusyTable.expect(10.U)

      // IntWB0 不做中央合并。
      dut.io.write(0).intWbBusyTable.poke(8.U)
      dut.io.read(0).intWbBusyTable.expect(0.U)
      // IntWB1 合并 ALU1/MUL0/FEX0；当前最大固定 latency 为 3，位图宽度为 4。
      dut.io.write(6).intWbBusyTable.poke(4.U)
      dut.io.read(6).intWbBusyTable.expect(4.U)
      dut.io.read(1).intWbBusyTable.expect(4.U)
      dut.io.read(2).intWbBusyTable.expect(4.U)
      dut.io.write(6).fpWbBusyTable.poke(4.U)
      dut.io.read(6).fpWbBusyTable.expect(0.U)
    }
  }
}
