package ansercore.backend.rob

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.UopParams
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero

class RobWbPreprocessSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private val p                                                  = BundleParams()
  private val scalar                                             = RobWbTopology.backend
  private def config(t: RobWbTopology, params: BundleParams = p) =
    RobParams.from(params, t.size, Some(t))

  it should "validate explicit source identities and symmetric non-transitive peer relations" in {
    val shape                           = RobWbShape.integer
    def src(id: String, peers: String*) = RobWbSource(id, shape, peers.toSet)
    intercept[IllegalArgumentException](RobWbTopology(Seq.empty))
    intercept[IllegalArgumentException](RobWbTopology(Seq(src("a", "a"), src("a", "a"))))
    intercept[IllegalArgumentException](RobWbTopology(Seq(src("a", "missing"))))
    intercept[IllegalArgumentException](RobWbTopology(Seq(src("a", "a", "b"), src("b", "b"))))
    val bridge                          = RobWbTopology(Seq(src("a", "a", "b"), src("b", "a", "b", "c"), src("c", "b", "c")))
    bridge.peers(1) shouldBe Seq(0, 1, 2)
    scalar.sources.map(_.peers.size).sorted shouldBe (Seq(1) ++ Seq.fill(4)(4) ++ Seq.fill(9)(9))
    intercept[IllegalArgumentException](scalar.index("absent"))
    val extended                        = RobWbTopology(scalar.sources :+ src("new-source", "new-source"))
    extended.sources.take(14) shouldBe scalar.sources
  }

  it should "match per-entry counting across mixed arithmetic memory and generation identities" in {
    test(new RobWbPreprocess(p, config(scalar))) { d =>
      zero(d.io.in); zero(d.io.redirect); d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
      val random = new scala.util.Random(815)
      for (cycle <- 0 until 180) {
        zero(d.io.in)
        val reports = scala.collection.mutable.Map.empty[Int, Int]
        val counts  = scala.collection.mutable.Map.empty[Int, Int].withDefaultValue(0)
        for (i <- scalar.sources.indices) {
          val domain   = if (scalar.sources(i).peers.size == 9) 0 else if (scalar.sources(i).peers.size == 4) 64 else 124
          val slot     = domain + (if (domain == 124) 0 else random.nextInt(8) * 8)
          val identity = slot + (if (random.nextBoolean()) 128 else 0)
          if (random.nextBoolean() && counts(identity) < 4) {
            val w = d.io.in(i)
            w.valid.poke(true.B); w.bits.robIdx.poke(identity.U)
            w.bits.completionIdx.poke(counts(identity).U)
            w.bits.flagsField.foreach { f => f.valid.poke(true.B); f.bits.poke((cycle % 32).U) }
            reports(i) = identity; counts(identity) += 1
          }
        }
        d.clock.step()
        for (i <- scalar.sources.indices) {
          d.io.out(i).valid.expect(reports.contains(i).B)
          reports.get(i).foreach { identity =>
            d.io.out(i).bits.robIdx.expect(identity.U)
            d.io.out(i).bits.completedCountField.foreach(_.expect(counts(identity).U))
            d.io.out(i).bits.flagsField.foreach { f => f.valid.expect(true.B); f.bits.expect((cycle % 32).U) }
          }
        }
      }
      // Invalid payload changes do not propagate through the held register.
      zero(d.io.in); d.io.in(0).valid.poke(true.B); d.io.in(0).bits.robIdx.poke(7.U)
      d.clock.step(); zero(d.io.in); d.io.in(0).bits.robIdx.poke(99.U); d.clock.step()
      d.io.out(0).valid.expect(false.B); d.io.out(0).bits.robIdx.expect(7.U)
    }
  }

  for (n <- Seq(1, 17)) {
    it should s"support $n explicit generic sources with a widened completion budget" in {
      val wide     = p.copy(uop = UopParams(8, 16, 8, 8))
      val topology = RobWbTopology.generic(n)
      test(new RobWbPreprocess(wide, config(topology, wide))) { d =>
        zero(d.io.in); zero(d.io.redirect); d.clock.step()
        for (i <- 0 until n) {
          d.io.in(i).valid.poke(true.B); d.io.in(i).bits.robIdx.poke((i / 16).U)
          d.io.in(i).bits.completionIdx.poke((i % 16).U)
        }
        d.clock.step()
        for (i <- 0 until n) {
          d.io.out(i).valid.expect(true.B)
          d.io.out(i).bits.completedCountField.foreach(_.expect((if (i < 16) n.min(16) else 1).U))
        }
      }
    }
  }

  it should "filter both redirect modes before counting across pointer wrap" in {
    val t = RobWbTopology.generic(4)
    test(new RobWbPreprocess(p, config(t))) { d =>
      zero(d.io.in); zero(d.io.redirect); d.clock.step()
      for (self <- Seq(false, true)) {
        zero(d.io.in); zero(d.io.redirect)
        for ((identity, i) <- Seq(255, 0, 0, 1).zipWithIndex) {
          d.io.in(i).valid.poke(true.B); d.io.in(i).bits.robIdx.poke(identity.U)
        }
        d.io.redirect.valid.poke(true.B); d.io.redirect.bits.robIdx.poke(0.U)
        d.io.redirect.bits.flushItself.poke(self.B); d.clock.step()
        d.io.out(0).valid.expect(true.B); d.io.out(0).bits.completedCountField.get.expect(1.U)
        for (i <- Seq(1, 2)) {
          d.io.out(i).valid.expect((!self).B)
          if (!self) d.io.out(i).bits.completedCountField.get.expect(2.U)
        }
        d.io.out(3).valid.expect(false.B)
      }
    }
  }

  it should "count bridge sources without requiring a transitive relation" in {
    val t = RobWbTopology(
      Seq(
        RobWbSource("int", RobWbShape.integer, Set("int", "bridge")),
        RobWbSource("bridge", RobWbShape.integer, Set("int", "bridge", "vec")),
        RobWbSource("vec", RobWbShape.integer, Set("bridge", "vec")),
      )
    )
    test(new RobWbPreprocess(p, config(t))) { d =>
      zero(d.io.in); zero(d.io.redirect); d.clock.step()
      for (pair <- Seq(Seq(0, 1), Seq(1, 2))) {
        zero(d.io.in)
        pair.foreach { i => d.io.in(i).valid.poke(true.B); d.io.in(i).bits.robIdx.poke(9.U) }
        d.clock.step(); pair.foreach(i => d.io.out(i).bits.completedCountField.get.expect(2.U))
      }
    }
  }

  it should "reject a missing sharing relation instead of undercounting silently" in {
    assertThrows[ChiselAssertionError] {
      test(new RobWbPreprocess(p, config(scalar))) { d =>
        zero(d.io.in); zero(d.io.redirect); d.clock.step()
        for (i <- Seq(scalar.index(RobWbTopology.exu(0)), scalar.index(RobWbTopology.exu(5)))) {
          d.io.in(i).valid.poke(true.B); d.io.in(i).bits.robIdx.poke(3.U)
        }
        d.clock.step()
      }
    }
  }

  it should "reject completion overflow before narrowing the count" in {
    val t = RobWbTopology.generic(8)
    assertThrows[ChiselAssertionError] {
      test(new RobWbPreprocess(p, config(t))) { d =>
        zero(d.io.in); zero(d.io.redirect); d.clock.step()
        d.io.in.foreach(_.valid.poke(true.B)); d.clock.step()
      }
    }
  }
}
