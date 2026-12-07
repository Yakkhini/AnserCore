package ansercore.backend.exu.csr

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.issue.IssueTestUtils.zero

class AnsCsrFrameworkSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "CSR field framework"
  it should "encode explicit bit positions and distinguish RO RW WARL and WLRL" in {
    import AnsCsrAccess._
    val rw   = AnsCsrFieldDef("RW", 5, 4, RW, "ordinary")
    val warl = AnsCsrFieldDef("WARL", 11, 10, WARL, "coerce", legalValues = Seq(0, 1, 3))
    val wlrl = AnsCsrFieldDef("WLRL", 17, 16, WLRL, "retain", reset = 2, legalValues = Seq(0, 2))
    val ro   = AnsCsrFieldDef("RO", 63, 63, RO, "fixed", reset = 1, stored = false)
    // Deliberately not sorted: packing must follow architectural positions, not Record order.
    val defn = AnsCsrDefinition("test", 0x7c0, Seq(wlrl, rw, ro, warl), false, "_csr_field_specifications")
    test(new AnsCsrRegister(defn)) { d =>
      zero(d.io.write)
      zero(d.io.event)
      d.io.read.expect(((BigInt(1) << 63) | (BigInt(2) << 16)).U)
      d.io.write.valid.poke(true.B)
      d.io.write.mask.poke(((BigInt(1) << 64) - 1).U)
      d.io.write.data.poke(((BigInt(3) << 4) | (BigInt(2) << 10) | (BigInt(1) << 16)).U)
      d.clock.step()
      d.io.read.expect(((BigInt(1) << 63) | (BigInt(2) << 16) | (BigInt(3) << 4)).U)
      d.io.write.data.poke(((BigInt(1) << 4) | (BigInt(3) << 10)).U)
      d.clock.step()
      d.io.write.valid.poke(false.B)
      d.io.read.expect(((BigInt(1) << 63) | (BigInt(3) << 10) | (BigInt(1) << 4)).U)
      d.io.event(rw).valid.poke(true.B)
      d.io.event(rw).bits.poke(2.U)
      d.clock.step()
      d.io.event(rw).valid.poke(false.B)
      d.io.read.expect(((BigInt(1) << 63) | (BigInt(3) << 10) | (BigInt(2) << 4)).U)
    }
  }
  it should "reject overlapping fields and impossible reset encodings before hardware is built" in {
    val a = AnsCsrFieldDef("A", 7, 4, AnsCsrAccess.RW, "a")
    val b = AnsCsrFieldDef("B", 5, 0, AnsCsrAccess.RW, "b")
    intercept[IllegalArgumentException](AnsCsrLayout.check(Seq(a, b)))
    intercept[IllegalArgumentException] {
      AnsCsrFieldDef("BAD", 1, 0, AnsCsrAccess.WARL, "bad reset", reset = 2, legalValues = Seq(0, 1))
    }
    intercept[IllegalArgumentException](AnsCsrLayout.check(Seq(a, a.copy(msb = 15, lsb = 12))))
  }
}
