package ansercore.backend.rob

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero

class AnsRobIdentitySpec extends AnyFlatSpec with ChiselScalatestTester {
  it should "retain allocated identity across both pointer wraps and ignore a different generation" in {
    val p = BundleParams()
    val c = AnsRobParams.from(p)
    test(new AnsRobBank(p, c, 0)) { d =>
      zero(d.io.head); zero(d.io.occupancy); d.io.readRowOH.poke(1.U); zero(d.io.writeAddr)
      zero(d.io.writeData); zero(d.io.clear); zero(d.io.writeback); zero(d.io.redirect)
      d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
      for ((head, identity) <- Seq(126 -> 128, 254 -> 0)) {
        d.io.head.flag.poke((head >= 128).B); d.io.head.value.poke((head & 127).U)
        d.io.occupancy.poke(4.U)
        d.io.writeData.valid.poke(true.B)
        val e = d.io.writeData.bits
        zero(e); e.allocFlag.poke((identity >= 128).B); e.valid.poke(true.B); e.group.numUops.poke(1.U);
        e.enqueuedUops.poke(1.U)
        e.group.numWB.poke(1.U); e.pendingWB.poke(1.U); e.group.retireCount.poke(1.U)
        d.clock.step(); d.io.writeData.valid.poke(false.B)
        d.io.readData.robIdx.expect(identity.U)
        d.io.writeback(0).valid.poke(true.B)
        d.io.writeback(0).bits.robIdx.poke((identity ^ 128).U)
        d.clock.step(); zero(d.io.writeback)
        d.io.readData.pendingWB.expect(1.U)
        d.io.writeback(0).valid.poke(true.B); d.io.writeback(0).bits.robIdx.poke(identity.U)
        d.io.readData.pendingWB.expect(0.U)
        d.clock.step(); zero(d.io.writeback)
        d.io.redirect.valid.poke(true.B); d.io.redirect.bits.robIdx.poke(((head + 1) & 255).U)
        d.io.release(0).valid.expect(true.B)
        d.clock.step(); zero(d.io.redirect)
        d.io.readData.valid.expect(false.B)
      }
    }
  }
  for (width <- Seq(4, 8)) {
    it should s"retire an entire $width lane prefix with a shared identity base" in {
      val p = BundleParams(commitWidth = width)
      val c = AnsRobParams.from(p)
      test(new AnsRobCommit(p, c)) { d =>
        zero(d.io.candidates); zero(d.io.consumed); zero(d.io.lineTag); d.io.lineValid.poke(true.B); zero(d.io.target)
        zero(d.io.blocked); zero(d.io.nonSpecBusy); zero(d.io.mmioBusy)
        zero(d.io.interruptPending); zero(d.io.wfiEvent); zero(d.io.criticalError); zero(d.io.oldestException)
        d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
        var base = 0
        while (base < 270) {
          val first = base % 8
          val count = math.min(width, 8 - first)
          d.io.lineTag.poke(((base & 255) >> 3).U)
          for (slot <- 0 until 8) {
            val e = d.io.candidates(slot)
            e.valid.poke(true.B); e.allocFlag.poke(((base & 128) != 0).B)
            e.group.numUops.poke(1.U); e.enqueuedUops.poke(1.U); e.group.retireCount.poke(1.U)
            e.normalReady.poke(true.B); e.readyForFault.poke(true.B)
            e.ftqOffset.poke(slot.U)
            d.io.consumed(slot).poke((slot < first).B)
          }
          d.io.commits.base.expect((base & 255).U)
          for (lane <- 0 until width) d.io.commits.commitValid(lane).expect((lane < count).B)
          d.io.deqCount.expect(count.U)
          d.io.pcQuery.bits.ftqOffset.expect((first + count - 1).U)
          d.clock.step()
          base += count
        }
      }
    }
  }
}
