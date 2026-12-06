package ansercore.backend.rob

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero

/** Exercise the two read-after-write views independently of the pre-count unit. */
class AnsRobWbBypassSpec extends AnyFlatSpec with ChiselScalatestTester {
  private val p = BundleParams()
  private val c = AnsRobParams.from(p, 4)
  it should "apply a repeated total once to both rows and preserve concurrent admission and flags" in {
    test(new AnsRobBank(p, c, 0)) { d =>
      zero(d.io.head); d.io.occupancy.poke(16.U); d.io.readRowOH.poke(1.U)
      zero(d.io.writeAddr); zero(d.io.writeData); zero(d.io.clear); zero(d.io.writeback); zero(d.io.redirect)
      d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
      def admit(row: Int, members: Int, enqueued: Int, debt: Int): Unit             = {
        d.io.writeAddr.poke(row.U); d.io.writeData.valid.poke(true.B); zero(d.io.writeData.bits)
        val e = d.io.writeData.bits
        e.valid.poke(true.B); e.group.numUops.poke(members.U); e.enqueuedUops.poke(enqueued.U)
        e.group.numWB.poke(4.U); e.pendingWB.poke(debt.U); e.group.retireCount.poke(1.U)
      }
      def wb(port: Int, identity: Int, count: Int, task: Int, flags: Int = 0): Unit = {
        val w = d.io.writeback(port)
        w.valid.poke(true.B); w.bits.robIdx.poke(identity.U); w.bits.completionIdx.poke(task.U)
        w.bits.completedCountField.get.poke(count.U)
        w.bits.flagsField.get.valid.poke((flags != 0).B); w.bits.flagsField.get.bits.poke(flags.U)
      }
      admit(0, 2, 1, 4); d.clock.step()
      admit(1, 1, 1, 1); d.clock.step(); d.io.writeData.valid.poke(false.B)
      for (i <- 0 until 3) wb(i, 0, 3, i, 1 << i)
      wb(3, 8, 1, 0)
      d.io.readData.pendingWB.expect(1.U); d.io.readData.fflags.expect(7.U)
      d.io.commitData.normalReady.expect(false.B); d.io.commitData.allEnqueued.expect(false.B)
      d.io.nextReadData.pendingWB.expect(0.U); d.io.nextCommitData.normalReady.expect(true.B)
      d.clock.step(); zero(d.io.writeback)
      d.io.readData.pendingWB.expect(1.U); d.io.nextReadData.pendingWB.expect(0.U)
      // Last member and last completion in the same cycle; preserve previously accumulated flags.
      admit(0, 2, 2, 1); d.io.writeData.bits.wflags.poke(true.B); d.io.writeData.bits.fflags.poke(7.U)
      wb(0, 0, 1, 3, 8); d.io.writeback(0).bits.robUopIdx.poke(1.U)
      d.io.commitData.allEnqueued.expect(true.B); d.io.commitData.normalReady.expect(true.B)
      d.io.commitData.fflags.expect(15.U); d.io.readData.pendingWB.expect(0.U)
      d.clock.step(); zero(d.io.writeback); d.io.writeData.valid.poke(false.B)
      d.io.commitData.normalReady.expect(true.B); d.io.readData.pendingWB.expect(0.U)
    }
  }

  it should "forward fault sealing to the cache and ignore residual and wrong-generation completions" in {
    test(new AnsRobBank(p, c, 0)) { d =>
      zero(d.io.head); d.io.occupancy.poke(1.U); d.io.readRowOH.poke(1.U)
      zero(d.io.writeAddr); zero(d.io.writeData); zero(d.io.clear); zero(d.io.writeback); zero(d.io.redirect)
      d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
      d.io.writeData.valid.poke(true.B)
      val e = d.io.writeData.bits
      e.valid.poke(true.B); e.group.numUops.poke(1.U); e.enqueuedUops.poke(1.U)
      e.group.numWB.poke(4.U); e.pendingWB.poke(4.U); e.group.retireCount.poke(1.U)
      d.clock.step(); d.io.writeData.valid.poke(false.B)
      val w = d.io.writeback(0)
      w.valid.poke(true.B); w.bits.robIdx.poke(128.U); w.bits.completedCountField.get.poke(1.U)
      d.clock.step(); d.io.readData.pendingWB.expect(4.U)
      w.bits.robIdx.poke(0.U); w.bits.faultFinalField.get.poke(true.B)
      w.bits.exceptionField.get.poke((1 << ExceptionBits.loadAccessFault).U)
      d.io.commitData.needFlush.expect(true.B); d.io.commitData.readyForFault.expect(true.B)
      d.io.commitData.normalReady.expect(false.B); d.io.readData.pendingWB.expect(3.U)
      d.clock.step(); zero(d.io.writeback)
      w.valid.poke(true.B); w.bits.completedCountField.get.poke(1.U); w.bits.completionIdx.poke(1.U)
      d.clock.step(); zero(d.io.writeback)
      d.io.readData.pendingWB.expect(3.U); d.io.commitData.readyForFault.expect(true.B)
      d.io.redirect.valid.poke(true.B); d.io.redirect.bits.robIdx.poke(0.U)
      d.io.redirect.bits.flushItself.poke(true.B)
      d.io.commitData.valid.expect(false.B)
    }
  }
}
