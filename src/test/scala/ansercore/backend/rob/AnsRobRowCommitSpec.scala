package ansercore.backend.rob

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero

class AnsRobRowCommitSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private val p                                                     = BundleParams(commitWidth = 8)
  private def idle(d: AnsRobTestHarness): Unit                      = {
    zero(d.io.enq.needAlloc); zero(d.io.enq.req); zero(d.io.writeback)
    zero(d.io.pcResponse)
    zero(d.io.redirectIn); zero(d.io.snapshotRestore); zero(d.io.bootPc)
    zero(d.io.csr.interrupt); zero(d.io.csr.trapResponse.bits)
    d.io.restoreDone.poke(true.B); d.io.walkApplied.poke(true.B)
    d.io.flushAccepted.poke(true.B); d.io.nonSpecBusy.poke(false.B)
    d.io.csr.trapResponse.valid.poke(false.B); d.io.csr.trapRequest.ready.poke(false.B)
    d.io.csr.wfiEvent.poke(false.B); d.io.csr.criticalErrorState.poke(false.B)
    d.io.lsq.mmioBusy.poke(false.B)
  }
  private def reset(d: AnsRobTestHarness): Unit                     = {
    idle(d); d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
  }
  private def admit(
    d:       AnsRobTestHarness,
    lane:    Int,
    index:   Int,
    debt:    Int     = 0,
    member:  Int     = 0,
    members: Int     = 1,
    arch:    Int     = 1,
    dest:    Boolean = false,
  ): Unit                                                           = {
    val r = d.io.enq.req(lane)
    r.valid.poke(true.B); d.io.enq.needAlloc(lane).poke(true.B)
    r.bits.robIdx.poke((index & 255).U); r.bits.robUopIdx.poke(member.U)
    r.bits.group.numUops.poke(members.U); r.bits.group.numWB.poke(debt.U)
    r.bits.group.retireCount.poke(arch.U); r.bits.lastOffset.poke((2 * lane).U)
    r.bits.intWen.poke(dest.B); r.bits.logicalDest.poke((member + 1).U)
    r.bits.pdest.poke((32 + member).U)
  }
  private def wb(d: AnsRobTestHarness, port: Int, index: Int): Unit = {
    d.io.writeback(port).valid.poke(true.B)
    d.io.writeback(port).bits.robIdx.poke((index & 255).U)
  }

  for (width <- Seq(4, 8)) {
    it should s"forward next-row completions on the row-advance cycle at commit width $width" in {
      test(new AnsRobTestHarness(p.copy(commitWidth = width), 8))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
          reset(d)
          for (base <- 0 until 16 by 4) {
            idle(d); d.io.nonSpecBusy.poke(true.B)
            for (lane <- 0 until 4) admit(d, lane, base + lane, debt = if (base < 8) 0 else 1)
            d.clock.step()
          }
          idle(d)
          if (width == 4) {
            d.io.lsq.deqCount.expect(4.U); d.clock.step()
          }
          // Hold the final portion of row 0 while raw WB enters its existing register.
          d.io.nonSpecBusy.poke(true.B)
          for (lane <- 0 until 8) wb(d, lane, 8 + lane)
          d.clock.step(); zero(d.io.writeback)
          // Registered WB updates row 1 in the very cycle that row 0 advances.
          d.io.nonSpecBusy.poke(false.B)
          d.io.lsq.deqCount.expect(width.U); d.clock.step()
          d.io.commits.base.expect(8.U); d.io.lsq.deqCount.expect(width.U)
          d.clock.step()
          if (width == 4) {
            d.io.commits.base.expect(12.U); d.io.lsq.deqCount.expect(4.U); d.clock.step()
          }
          d.io.debug.occupancy.expect(0.U); d.io.lsq.deqCount.expect(0.U)
        }
    }
  }

  it should "switch rows without bubbles, preserve every head offset, and decouple eight retirements from four RAB outputs" in {
    test(new AnsRobTestHarness(p, 8)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      // Maximum credits (32) and architectural count (64), followed immediately by eight LSQ permits.
      reset(d)
      for (index <- 0 until 8) {
        idle(d); d.io.nonSpecBusy.poke(true.B)
        for (lane <- 0 until 4) admit(d, lane, index, member = lane, members = 4, arch = 8, dest = true)
        d.clock.step()
      }
      for (base <- 8 until 16 by 4) {
        idle(d); d.io.nonSpecBusy.poke(true.B)
        for (lane <- 0 until 4) {
          admit(d, lane, base + lane, debt = 1)
          d.io.enq.req(lane).bits.commitType.poke(CommitType.atomic.U)
        }
        d.clock.step()
      }
      idle(d); d.io.nonSpecBusy.poke(true.B)
      for (lane <- 0 until 8) wb(d, lane, 8 + lane)
      d.clock.step(); zero(d.io.writeback); d.clock.step()
      d.io.nonSpecBusy.poke(false.B)
      d.io.lsq.deqCount.expect(8.U); d.io.csr.retiredInstr.expect(64.U)
      d.io.rabCommits.commitValid.foreach(_.expect(false.B))
      d.clock.step()
      d.io.debug.rabPending.expect(32.U)
      d.io.lsq.deqCount.expect(8.U); d.io.lsq.lcommit.expect(8.U); d.io.lsq.scommit.expect(8.U)
      d.io.rabCommits.commitValid.foreach(_.expect(true.B))
      d.clock.step()
      d.io.debug.occupancy.expect(0.U); d.io.debug.rabPending.expect(28.U)
      d.clock.step(7); d.io.debug.rabPending.expect(0.U); d.io.debug.rabOccupancy.expect(0.U)

      // A hole at every possible head offset, with two fully-ready rows behind it.
      for (offset <- 0 until 8) {
        reset(d)
        for (base <- 0 until 24 by 4) {
          idle(d); d.io.nonSpecBusy.poke(true.B)
          for (lane <- 0 until 4) admit(d, lane, base + lane, debt = if (base + lane == offset) 1 else 0)
          d.clock.step()
        }
        idle(d)
        d.io.lsq.deqCount.expect(offset.U); d.clock.step()
        d.io.robDeqPtr.value.expect(offset.U); d.io.lsq.deqCount.expect(0.U)
        wb(d, 0, offset); d.clock.step(); zero(d.io.writeback)
        d.io.lsq.deqCount.expect(0.U) // WB input register precedes the row cache.
        d.clock.step()
        d.io.lsq.deqCount.expect((8 - offset).U); d.clock.step()
        d.io.commits.base.expect(8.U); d.io.lsq.deqCount.expect(8.U); d.clock.step()
        d.io.commits.base.expect(16.U); d.io.lsq.deqCount.expect(8.U); d.clock.step()
        d.io.debug.occupancy.expect(0.U); d.clock.step(2); d.io.lsq.deqCount.expect(0.U)
      }

      // Scoreboard uses two registered completion stages and row-limited retirement.
      reset(d)
      val random        = new scala.util.Random(0x8caceL)
      val queue         = scala.collection.mutable.ArrayBuffer.empty[Int]
      val sent          = scala.collection.mutable.Set.empty[Int]
      val done          = scala.collection.mutable.Set.empty[Int]
      var wbRegister    = Seq.empty[Int]
      var cacheRegister = Seq.empty[Int]
      var allocated     = 0
      var retired       = 0
      var cycle         = 0
      while ((allocated < 600 || queue.nonEmpty) && cycle < 1800) {
        idle(d)
        done ++= cacheRegister
        val expected = queue.takeWhile(done).take(math.min(8, 8 - (retired & 7))).toSeq
        d.io.lsq.deqCount.expect(expected.size.U)
        d.io.debug.occupancy.expect(queue.size.U)
        d.io.commits.base.expect((retired & 255).U)
        val demand   = math.min(600 - allocated, random.nextInt(5))
        for (lane <- 0 until demand) d.io.enq.needAlloc(lane).poke(true.B)
        val add      = if (d.io.enq.canAcceptForDispatch.peek().litToBoolean) demand else 0
        for (lane <- 0 until add) admit(d, lane, allocated + lane, debt = 1)
        val reports  = random.shuffle(queue.filterNot(sent).toSeq).take(1 + random.nextInt(8))
        for ((index, port) <- reports.zipWithIndex) wb(d, port, index)
        cacheRegister = wbRegister; wbRegister = reports; sent ++= reports
        queue.remove(0, expected.size); queue ++= allocated until allocated + add
        allocated += add; retired += expected.size
        d.clock.step(); cycle += 1
      }
      retired shouldBe 600
      d.io.debug.occupancy.expect(0.U)
    }
  }

  it should "reload an unaligned head after repeated redirects and reject a killed cached suffix" in {
    test(new AnsRobTestHarness(p, 8)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      reset(d)
      for (base <- 0 until 32 by 4) {
        idle(d); d.io.nonSpecBusy.poke(true.B)
        for (lane <- 0 until 4) admit(d, lane, base + lane, debt = if (base + lane == 5) 1 else 0, dest = true)
        d.clock.step()
      }
      idle(d); d.io.lsq.deqCount.expect(5.U); d.clock.step()
      d.io.robDeqPtr.value.expect(5.U); d.io.debug.rabPending.expect(5.U)
      d.io.redirectIn.valid.poke(true.B); d.io.redirectIn.bits.robIdx.poke(18.U)
      d.clock.step(); zero(d.io.redirectIn)
      d.io.nonSpecBusy.poke(true.B)
      wb(d, 0, 25); d.clock.step(); zero(d.io.writeback)
      var cycles = 0
      while (!d.io.commits.isWalk.peek().litToBoolean && cycles < 50) {
        d.io.lsq.deqCount.expect(0.U); d.clock.step(); cycles += 1
      }
      cycles should be < 50
      d.io.commits.walkValid.foreach(_.expect(true.B)) // slots 5..12 span two physical rows.
      d.clock.step()
      // Interrupt the first replay while the RAB still has replay credits.
      d.io.redirectIn.valid.poke(true.B); d.io.redirectIn.bits.robIdx.poke(12.U)
      d.clock.step(); zero(d.io.redirectIn)
      var walked = 0
      cycles = 0
      while (d.io.recovering.peek().litToBoolean && cycles < 80) {
        d.io.lsq.deqCount.expect(0.U)
        walked += d.io.commits.walkValid.count(_.peek().litToBoolean)
        d.clock.step(); cycles += 1
      }
      cycles should be < 80; walked shouldBe 8
      d.io.debug.occupancy.expect(8.U); d.io.debug.rabOccupancy.expect(8.U)
      d.io.nonSpecBusy.poke(false.B)
      wb(d, 0, 5); d.clock.step(); zero(d.io.writeback)
      d.io.lsq.deqCount.expect(0.U); d.clock.step()
      d.io.lsq.deqCount.expect(3.U); d.clock.step()
      d.io.lsq.deqCount.expect(5.U); d.clock.step()
      d.io.debug.occupancy.expect(0.U)
      // Reuse the just-flushed slots: the old, ready snapshot must not retire their replacements.
      for (lane <- 0 until 4) admit(d, lane, 13 + lane, debt = 1)
      d.clock.step(); idle(d)
      d.io.lsq.deqCount.expect(0.U); d.clock.step(); d.io.lsq.deqCount.expect(0.U)
      for (lane <- 0 until 4) wb(d, lane, 13 + lane)
      d.clock.step(); zero(d.io.writeback); d.io.lsq.deqCount.expect(0.U); d.clock.step()
      d.io.lsq.deqCount.expect(3.U); d.clock.step()
      d.io.lsq.deqCount.expect(1.U); d.clock.step()
      d.io.debug.occupancy.expect(0.U); d.clock.step(4); d.io.debug.rabOccupancy.expect(0.U)
    }
  }
}
