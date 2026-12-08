package ansercore.backend.dispatch

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero

class AnsRegCacheTagTableSpec extends AnyFlatSpec with ChiselScalatestTester {
  it should "publish WB hints, replace old tags and invalidate on allocation or redirect" in {
    test(new AnsRegCacheTagTable(BundleParams(), 1, 2, 1)) { d =>
      zero(d.io.fill); zero(d.io.allocPregs); d.io.flush.poke(false.B)
      d.io.read(0).ren.poke(true.B); d.io.read(0).tag.poke(7.U)
      d.io.fill(0).valid.poke(true.B); d.io.fill(0).bits.slot.poke(3.U); d.io.fill(0).bits.tag.poke(7.U)
      d.io.read(0).valid.expect(false.B)
      d.clock.step(); zero(d.io.fill)
      d.io.read(0).valid.expect(true.B); d.io.read(0).addr.expect(3.U)
      d.io.fill(0).valid.poke(true.B); d.io.fill(0).bits.slot.poke(3.U); d.io.fill(0).bits.tag.poke(8.U)
      d.io.read(0).valid.expect(false.B)
      d.clock.step(); zero(d.io.fill); d.io.read(0).valid.expect(false.B)
      d.io.read(0).tag.poke(8.U); d.io.read(0).valid.expect(true.B)
      d.io.allocPregs(0).valid.poke(true.B); d.io.allocPregs(0).bits.poke(8.U)
      d.io.read(0).valid.expect(false.B); d.clock.step(); zero(d.io.allocPregs)
      d.io.read(0).valid.expect(false.B)
      d.io.fill(1).valid.poke(true.B); d.io.fill(1).bits.slot.poke(5.U); d.io.fill(1).bits.tag.poke(8.U)
      d.clock.step(); zero(d.io.fill); d.io.read(0).valid.expect(true.B)
      d.io.flush.poke(true.B); d.clock.step(); d.io.flush.poke(false.B)
      d.io.read(0).valid.expect(false.B)
    }
  }
}
