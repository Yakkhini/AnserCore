package ansercore.backend.datapath

import chisel3._
import chisel3.util._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero
import ansercore.backend.rename.AnsRenameRedirect

class AnsReadRetryHarness(enabled: Boolean) extends Module {
  val p      = BundleParams()
  val io     = IO(new Bundle {
    val valid  = Input(Vec(3, Bool()))
    val rob    = Input(Vec(3, UInt(p.robIndexWidth.W)))
    val accept = Input(Vec(3, Bool()))
    val flush  = Input(Valid(new AnsRenameRedirect(p)))
    val grant  = Output(Vec(3, Vec(2, Bool())))
    val boost  = Output(UInt(3.W))
    val addr   = Output(Vec(2, UInt(8.W)))
  })
  val groups = Map(
    0 -> Seq(AnsReadPortMember(0, 0, 0, 0), AnsReadPortMember(1, 0, 0, 1)),
    1 -> Seq(AnsReadPortMember(2, 1, 1, 0), AnsReadPortMember(1, 1, 1, 1)),
  )
  val arb    = Module(new AnsRFReadArbiter(groups, 2, 3, 2, 8))
  for {
    e <- 0 until 3
    s <- 0 until 2
  } {
    arb.io.reqValid(e)(s) := io.valid(e) && (e == 1 || (e == 0 && s == 0) || (e == 2 && s == 1)).B
    arb.io.reqAddr(e)(s)  := (10 * e + s + 1).U
  }
  io.boost := 0.U
  if (enabled) {
    val retry = Module(new AnsReadRetryPriority(p, 3))
    retry.io.flush := io.flush
    for (e <- 0 until 3) {
      retry.io.request(e).valid          := io.valid(e)
      retry.io.request(e).bits.robIdx    := io.rob(e)
      retry.io.request(e).bits.robUopIdx := 0.U
      retry.io.readFailed(e)             := io.valid(e) && !arb.io.grant(e).asUInt.andR
      retry.io.accepted(e)               := io.valid(e) && io.accept(e) && arb.io.grant(e).asUInt.andR
    }
    io.boost       := retry.io.boostExuOH
  }
  arb.io.boostExuOH := io.boost
  io.grant := arb.io.grant
  io.addr  := arb.io.portAddr
}

class AnsIssueSafetySpec extends AnyFlatSpec with ChiselScalatestTester {
  it should "preserve WB values with sparse fills, tag replacement and a non-power-of-two capacity" in {
    val p = BundleParams(enableRegCache = true, intRegCacheEntries = 5)
    test(new AnsRegCache(p, numRead = 5, numWrite = 3)) { d =>
      val random   = new scala.util.Random(20261207L)
      val contents = Array.fill[Option[(Int, BigInt)]](5)(None)
      var next     = 0
      for (cycle <- 0 until 100) {
        zero(d.io.alloc); zero(d.io.write)
        val flush     = cycle % 19 == 18
        d.io.flush.poke(flush.B)
        val allocated = if (cycle % 4 == 0) Some(1 + random.nextInt(20)) else None
        allocated.foreach { tag => d.io.alloc(0).valid.poke(true.B); d.io.alloc(0).bits.poke(tag.U) }
        val tags      = random.shuffle((1 to 20).toList).take(3)
        val fills     = scala.collection.mutable.ArrayBuffer.empty[(Int, Int, BigInt)]
        for (w <- 0 until 3) {
          val enabled = random.nextBoolean()
          val data    = BigInt(cycle * 1000 + tags(w))
          d.io.write(w).wen.poke(enabled.B); d.io.write(w).addr.poke(tags(w).U); d.io.write(w).data.poke(data.U)
          val valid   = enabled && !flush && !allocated.contains(tags(w))
          d.io.fill(w).valid.expect(valid.B)
          if (valid) {
            val slot = (next + fills.size) % 5
            d.io.fill(w).bits.slot.expect(slot.U)
            fills += ((slot, tags(w), data))
          }
        }
        val expected  = (0 until 5).map { i =>
          val tag   = contents(i).map(_._1).getOrElse(1)
          d.io.read(i).ren.poke(true.B); d.io.read(i).addr.poke(i.U); d.io.read(i).tag.poke(tag.U)
          val value = contents(i).filter { case (t, _) =>
            !flush && !allocated.contains(t) && !fills.exists { case (slot, newTag, _) => slot == i || newTag == t }
          }
          d.io.read(i).hit.expect(value.nonEmpty.B)
          value
        }
        d.clock.step()
        for {
          i          <- 0 until 5
          (_, value) <- expected(i)
        } d.io.read(i).data.expect(value.U)
        for (i <- 0 until 5) {
          if (flush || contents(i).exists { case (tag, _) => allocated.contains(tag) || fills.exists(_._2 == tag) }) {
            contents(i) = None
          }
        }
        fills.foreach { case (slot, tag, data) => contents(slot) = Some((tag, data)) }
        next = if (flush) 0 else (next + fills.size) % 5
      }
    }
  }

  it should "rotate among saturated requests and distinguish uops within one ROB entry" in {
    test(new AnsReadRetryPriority(BundleParams(), 3)) { d =>
      zero(d.io.flush)
      for (e <- 0 until 3) {
        d.io.request(e).valid.poke(true.B)
        d.io.request(e).bits.robIdx.poke(10.U)
        d.io.request(e).bits.robUopIdx.poke(e.U)
        d.io.readFailed(e).poke(true.B)
        d.io.accepted(e).poke(false.B)
      }
      d.io.boostExuOH.expect(0.U)
      d.clock.step(7)
      // Outstanding requests can remain blocked by WB even after all read grants succeed.
      for (e <- 0 until 3) d.io.readFailed(e).poke(false.B)
      for {
        _ <- 0 until 3
        e <- 0 until 3
      } {
        d.io.boostExuOH.expect((1 << e).U)
        d.clock.step()
      }
      d.io.request(0).bits.robUopIdx.poke(3.U)
      d.io.boostExuOH.expect(2.U)
      d.io.accepted(1).poke(true.B)
      d.clock.step()
      d.io.boostExuOH.expect(4.U)
      d.io.accepted(2).poke(true.B)
      d.clock.step()
      d.io.boostExuOH.expect(0.U)
    }
  }

  it should "allocate distinct WB slots, wrap, invalidate hints and prioritize allocation over fill" in {
    val p = BundleParams(enableRegCache = true, intRegCacheEntries = 4)
    test(new AnsRegCache(p, numRead = 2, numWrite = 2)) { d =>
      zero(d.io.alloc); zero(d.io.write)
      d.io.flush.poke(false.B)
      for (r <- d.io.read) { r.ren.poke(false.B); r.addr.poke(0.U); r.tag.poke(0.U) }
      def fill(a: Int, b: Int, slot: Int): Unit = {
        for ((tag, i) <- Seq(a, b).zipWithIndex) {
          d.io.write(i).wen.poke(true.B); d.io.write(i).addr.poke(tag.U); d.io.write(i).data.poke((tag * 100).U)
          d.io.fill(i).valid.expect(true.B); d.io.fill(i).bits.slot.expect(((slot + i) % 4).U)
        }
        d.clock.step(); zero(d.io.write)
      }
      fill(5, 6, 0)
      for (i <- 0 until 2) {
        d.io.read(i).ren.poke(true.B); d.io.read(i).addr.poke(i.U); d.io.read(i).tag.poke((5 + i).U)
        d.io.read(i).hit.expect(true.B)
      }
      d.clock.step()
      d.io.read(0).data.expect(500.U); d.io.read(1).data.expect(600.U)
      fill(7, 8, 2)
      d.io.read(0).hit.expect(true.B)
      d.io.write(0).wen.poke(true.B); d.io.write(0).addr.poke(9.U); d.io.write(0).data.poke(900.U)
      d.io.read(0).hit.expect(false.B) // same-cycle overwrite is a miss
      d.clock.step(); zero(d.io.write)
      d.io.read(0).hit.expect(false.B) // stale hint cannot read tag 9 as tag 5
      d.io.read(0).tag.poke(9.U); d.io.read(0).hit.expect(true.B)
      d.io.alloc(0).valid.poke(true.B); d.io.alloc(0).bits.poke(9.U)
      d.io.write(0).wen.poke(true.B); d.io.write(0).addr.poke(9.U)
      d.io.fill(0).valid.expect(false.B); d.io.read(0).hit.expect(false.B)
      d.clock.step(); zero(d.io.alloc); zero(d.io.write)
      d.io.read(0).hit.expect(false.B)
      d.io.read(1).hit.expect(true.B)
      d.io.flush.poke(true.B); d.io.read(1).hit.expect(false.B)
      d.clock.step(); d.io.flush.poke(false.B); d.io.read(1).hit.expect(false.B)
    }
  }

  for (enabled <- Seq(false, true)) {
    it should s"coordinate both read ports and preserve retry ownership (enabled=$enabled)" in {
      test(new AnsReadRetryHarness(enabled)) { d =>
        zero(d.io.flush)
        for (e <- 0 until 3) {
          d.io.valid(e).poke(true.B); d.io.rob(e).poke((10 + e).U); d.io.accept(e).poke(true.B)
        }
        for (_ <- 0 until 7) { d.io.grant(1)(0).expect(false.B); d.clock.step() }
        d.io.grant(1)(0).expect(enabled.B); d.io.grant(1)(1).expect(enabled.B)
        if (enabled) {
          d.io.addr(0).expect(11.U); d.io.addr(1).expect(12.U)
          d.io.accept(1).poke(false.B)                   // another resource blocks the whole attempt
          d.clock.step(); d.io.boost.expect(2.U)
          d.io.valid(1).poke(false.B); d.clock.step(3)
          d.io.valid(1).poke(true.B); d.io.boost.expect(2.U)
          d.io.rob(1).poke(20.U); d.io.boost.expect(0.U) // new uop cannot inherit the count
          d.clock.step(7); d.io.boost.expect(2.U)
          d.io.flush.valid.poke(true.B); d.io.flush.bits.robIdx.poke(19.U)
          d.io.boost.expect(0.U); d.clock.step(); zero(d.io.flush)
          d.io.boost.expect(0.U)
          d.io.accept(1).poke(true.B); d.clock.step(7)
          d.io.boost.expect(2.U); d.clock.step(); d.io.boost.expect(0.U)
        } else { d.clock.step(10); d.io.grant(1)(0).expect(false.B) }
      }
    }
  }
}
