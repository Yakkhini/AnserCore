package ansercore.backend.datapath
import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero
class AnsPcTargetMemSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "reference-counted FTQ PC service"
  it should "merge same-block allocations, hold reads and reject live slot reuse" in {
    test(new AnsPcTargetMem(BundleParams(), 2, 4)) { d =>
      zero(d.io.probe); zero(d.io.acquire); zero(d.io.release)
      d.io.read.foreach { r => zero(r.valid); zero(r.ftqPtr); zero(r.ftqOffset) }
      d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
      for (i <- 0 until 2) {
        d.io.acquire(i).valid.poke(true.B); d.io.acquire(i).bits.ftqPtr.value.poke(3.U)
        d.io.acquire(i).bits.base.poke(0x1000.U)
      }
      d.clock.step(); zero(d.io.acquire)
      d.io.read(0).valid.poke(true.B); d.io.read(0).ftqPtr.value.poke(3.U); d.io.read(0).ftqOffset.poke(3.U)
      d.clock.step(); d.io.read(0).pc.expect(0x1006.U); d.io.read(0).valid.poke(false.B)
      d.io.probe(0).valid.poke(true.B); d.io.probe(0).bits.ftqPtr.value.poke(3.U)
      d.io.probe(0).bits.ftqPtr.flag.poke(true.B); d.io.probe(0).bits.base.poke(0x2000.U)
      d.io.available.expect(false.B)
      d.io.release(0).valid.poke(true.B); d.io.release(0).bits.value.poke(3.U)
      d.clock.step(); d.io.available.expect(false.B)
      d.clock.step(); zero(d.io.release); d.io.available.expect(true.B)
      d.io.read(0).pc.expect(0x1006.U)
      d.io.acquire(0).valid.poke(true.B); d.io.acquire(0).bits.ftqPtr.value.poke(3.U)
      d.io.acquire(0).bits.ftqPtr.flag.poke(true.B); d.io.acquire(0).bits.base.poke(0x2000.U)
      d.clock.step(); zero(d.io.acquire)
      d.io.read(1).valid.poke(true.B); d.io.read(1).ftqPtr.value.poke(3.U); d.io.read(1).ftqPtr.flag.poke(true.B)
      d.clock.step(); d.io.read(1).pc.expect(0x2000.U)
    }
  }
}
