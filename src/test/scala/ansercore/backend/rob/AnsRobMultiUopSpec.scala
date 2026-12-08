package ansercore.backend.rob

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.AnsUopParams
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero

/** Synthetic groups exercise the ROB contract without introducing a fake ISA instruction. */
class AnsRobMultiUopSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private val p                                                                                      = BundleParams(uop = AnsUopParams(8, 12, 8, 8))
  private def idle(d: AnsRobTestHarness): Unit                                                       = {
    zero(d.io.pcResponse);
    zero(d.io.enq.needAlloc); zero(d.io.enq.req); zero(d.io.writeback)
    zero(d.io.redirectIn); zero(d.io.snapshotRestore); zero(d.io.bootPc)
    zero(d.io.csr.interrupt); zero(d.io.csr.trapResponse.bits)
    d.io.restoreDone.poke(false.B); d.io.walkApplied.poke(true.B)
    d.io.flushAccepted.poke(true.B); d.io.nonSpecBusy.poke(false.B)
    d.io.csr.trapResponse.valid.poke(false.B); d.io.csr.trapRequest.ready.poke(false.B)
    d.io.csr.wfiEvent.poke(false.B); d.io.csr.criticalErrorState.poke(false.B)
    d.io.lsq.mmioBusy.poke(false.B)
  }
  private def start(d: AnsRobTestHarness): Unit                                                      = {
    idle(d); d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
  }
  private def enqueue(
    d:           AnsRobTestHarness,
    lane:        Int,
    member:      Int,
    members:     Int,
    completions: Int,
    arch:        Int     = 1,
    dest:        Boolean = false,
    index:       Int     = 0,
  ): Unit                                                                                            = {
    val r = d.io.enq.req(lane)
    r.valid.poke(true.B); d.io.enq.needAlloc(lane).poke(true.B)
    r.bits.robIdx.poke(index.U); r.bits.robUopIdx.poke(member.U)
    r.bits.group.numUops.poke(members.U); r.bits.group.numWB.poke(completions.U)
    r.bits.group.retireCount.poke(arch.U)
    r.bits.lastIsRvc.poke(false.B)
    r.bits.intWen.poke(dest.B); r.bits.logicalDest.poke((member + 1).U)
    r.bits.pdest.poke((member + 40).U)
  }
  private def wb(d: AnsRobTestHarness, port: Int, member: Int, event: Int = 0, index: Int = 0): Unit = {
    val w = d.io.writeback(port)
    w.valid.poke(true.B); w.bits.robIdx.poke(index.U)
    w.bits.robUopIdx.poke(member.U); w.bits.completionIdx.poke(event.U)
  }
  private def expectBlocked(d: AnsRobTestHarness): Unit                                              = d.io.commits.commitValid.foreach(_.expect(false.B))

  behavior of "generic ROB completion groups"

  it should "accept four independent completions from one member without store classification" in {
    test(new AnsRobTestHarness(p, 4)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      start(d); enqueue(d, 0, 0, 1, 4); d.clock.step(); idle(d)
      // Two events on the same member in each cycle, including IDs beyond the old one-bit kind.
      wb(d, 0, 0, 3); wb(d, 1, 0, 1); d.clock.step(); idle(d)
      d.io.debug.head.pendingWB.expect(2.U); expectBlocked(d)
      wb(d, 0, 0, 2); wb(d, 1, 0, 0); d.clock.step(); idle(d); expectBlocked(d); d.clock.step()
      d.io.commits.commitValid(0).expect(true.B)
      d.io.csr.retiredInstr.expect(1.U); d.io.debug.head.numUops.expect(1.U)
      d.clock.step(); d.io.debug.occupancy.expect(0.U)
    }
  }

  it should "admit six members across cycles with concurrent completion and retire six mappings once" in {
    test(new AnsRobTestHarness(p, 4)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      start(d)
      for (i <- 0 until 4) enqueue(d, i, i, 6, 8, dest = true)
      d.clock.step(); idle(d)
      for (i <- 0 until 4) wb(d, i, i)
      d.clock.step(); idle(d)
      d.io.debug.head.pendingWB.expect(4.U); expectBlocked(d)
      for (i <- 0 until 2) enqueue(d, i, i + 4, 6, 8, dest = true)
      d.clock.step(); idle(d)
      d.io.debug.head.enqueuedUops.expect(6.U); d.io.debug.occupancy.expect(1.U)
      for (i <- 0 until 4) wb(d, i, 4 + i / 2, i % 2)
      d.clock.step(); idle(d); expectBlocked(d); d.clock.step()
      d.io.commits.commitValid(0).expect(true.B); d.io.csr.retiredInstr.expect(1.U)
      d.io.commits.info(0).realDestSize.expect(6.U)
      d.clock.step()
      for (i <- 0 until 4) {
        d.io.rabCommits.commitValid(i).expect(true.B); d.io.rabCommits.info(i).pdest.expect((40 + i).U)
      }
      d.clock.step()
      for (i <- 0 until 4) d.io.rabCommits.commitValid(i).expect((i < 2).B)
      d.io.rabCommits.info(0).pdest.expect(44.U); d.io.rabCommits.info(1).pdest.expect(45.U)
      d.clock.step(); d.io.rabCommits.commitValid.foreach(_.expect(false.B))
    }
  }

  it should "keep a zero-pending group blocked until all members arrive" in {
    test(new AnsRobTestHarness(p, 2)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      start(d)
      for (i <- 0 until 4) enqueue(d, i, i, 6, 0)
      d.clock.step(); idle(d); d.clock.step(2); expectBlocked(d)
      d.io.debug.head.pendingWB.expect(0.U)
      enqueue(d, 0, 4, 6, 0); d.clock.step(); idle(d); expectBlocked(d)
      enqueue(d, 0, 5, 6, 0); d.clock.step(); idle(d)
      d.io.commits.commitValid(0).expect(true.B); d.io.csr.retiredInstr.expect(1.U)
    }
  }

  it should "wait for non-final faults and preserve equal-cause identity across cycles" in {
    test(new AnsRobTestHarness(p, 2)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      start(d); enqueue(d, 0, 0, 1, 3); d.clock.step(); idle(d)
      wb(d, 0, 0, 2)
      d.io.writeback(0).bits.exceptionBits.poke((1 << ExceptionBits.loadAccessFault).U)
      d.io.writeback(0).bits.trapValue.poke(0x222.U)
      d.clock.step(); idle(d); d.clock.step(2)
      expectBlocked(d); d.io.csr.trapRequest.valid.expect(false.B)
      wb(d, 1, 0, 0)
      d.io.writeback(1).bits.exceptionBits.poke((1 << ExceptionBits.loadAccessFault).U)
      d.io.writeback(1).bits.trapValue.poke(0x111.U)
      d.clock.step(); idle(d); d.clock.step()
      d.io.csr.trapRequest.valid.expect(false.B)
      wb(d, 0, 0, 1); d.clock.step(); idle(d); d.clock.step(3)
      d.io.csr.trapRequest.valid.expect(true.B); d.io.csr.trapRequest.bits.trapValue.expect(0x111.U)
      d.io.csr.retiredInstr.expect(0.U)
    }
  }

  it should "honor an explicit terminal fault without clearing remaining completion debt" in {
    test(new AnsRobTestHarness(p, 2)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      start(d); enqueue(d, 0, 0, 1, 3); d.clock.step(); idle(d)
      d.io.nonSpecBusy.poke(true.B)
      wb(d, 0, 0)
      d.io.writeback(0).bits.exceptionBits.poke((1 << ExceptionBits.storeAccessFault).U)
      d.io.writeback(0).bits.trapValue.poke(0xdead.U); d.io.writeback(0).bits.faultFinal.poke(true.B)
      d.clock.step(); zero(d.io.writeback); d.clock.step(2)
      d.io.debug.head.pendingWB.expect(2.U); d.io.debug.head.faultFinal.expect(true.B)
      expectBlocked(d); d.io.csr.trapRequest.valid.expect(false.B)
      // A residual cancelled producer cannot replace the sealed fault metadata.
      wb(d, 0, 0, 2); d.io.writeback(0).bits.exceptionBits.poke((1 << ExceptionBits.loadMisaligned).U)
      d.io.writeback(0).bits.trapValue.poke(0xbeef.U)
      d.clock.step(); zero(d.io.writeback); d.clock.step()
      d.io.debug.head.pendingWB.expect(2.U); d.io.debug.head.needFlush.expect(true.B)
      d.io.nonSpecBusy.poke(false.B); d.clock.step(2)
      d.io.csr.trapRequest.valid.expect(true.B); d.io.csr.trapRequest.bits.trapValue.expect(0xdead.U)
    }
  }

  it should "flush incomplete groups and reuse the same index with a fresh completion count" in {
    test(new AnsRobTestHarness(p, 2)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      start(d); enqueue(d, 0, 0, 6, 7); d.clock.step(); idle(d)
      wb(d, 0, 0, 0)
      d.io.redirectIn.valid.poke(true.B); d.io.redirectIn.bits.robIdx.poke(0.U)
      d.io.redirectIn.bits.flushItself.poke(true.B)
      d.clock.step(); idle(d)
      var cycles = 0
      while (d.io.recovering.peek().litToBoolean && cycles < 50) {
        d.io.restoreDone.poke(true.B); d.clock.step(); cycles += 1
      }
      cycles should be < 50
      idle(d); d.io.debug.occupancy.expect(0.U)
      enqueue(d, 0, 0, 1, 1); d.clock.step(); idle(d)
      d.io.debug.head.pendingWB.expect(1.U); expectBlocked(d)
      wb(d, 0, 0); d.clock.step(); idle(d); expectBlocked(d); d.clock.step(); d.io.commits.commitValid(0).expect(true.B)
    }
  }

  it should "restore a surviving six-destination group using widened RAB walk credits" in {
    test(new AnsRobTestHarness(p, 4)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      start(d)
      for (i <- 0 until 4) enqueue(d, i, i, 6, 6, dest = true)
      d.clock.step(); idle(d)
      for (i <- 0 until 2) enqueue(d, i, i + 4, 6, 6, dest = true)
      d.clock.step(); idle(d)
      enqueue(d, 0, 0, 1, 1, dest = true, index = 1)
      d.clock.step(); idle(d)
      d.io.redirectIn.valid.poke(true.B); d.io.redirectIn.bits.robIdx.poke(0.U)
      d.io.redirectIn.bits.flushItself.poke(false.B)
      d.clock.step(); idle(d)
      val walked = scala.collection.mutable.ArrayBuffer.empty[Int]
      var cycles = 0
      while (d.io.recovering.peek().litToBoolean && cycles < 60) {
        for (i <- 0 until 4 if d.io.rabCommits.walkValid(i).peek().litToBoolean)
          walked += d.io.rabCommits.info(i).pdest.peek().litValue.toInt
        d.io.restoreDone.poke(true.B); d.clock.step(); cycles += 1
      }
      cycles should be < 60; walked.toSeq shouldBe (40 until 46)
      d.io.debug.occupancy.expect(1.U); d.io.debug.rabOccupancy.expect(6.U)
      d.io.debug.head.group.numWB.expect(6.U); d.io.debug.head.pendingWB.expect(6.U)
    }
  }

  for (scenario <- Seq("duplicate", "underflow", "member", "description", "capacity")) {
    it should s"reject invalid $scenario reports or group declarations" in {
      assertThrows[ChiselAssertionError] {
        test(new AnsRobTestHarness(p, 2)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
          start(d); enqueue(d, 0, 0, 2, if (scenario == "capacity") 13 else if (scenario == "underflow") 1 else 2)
          if (scenario == "member") d.io.enq.req(0).bits.robUopIdx.poke(1.U)
          d.clock.step(); idle(d)
          if (scenario == "description") {
            enqueue(d, 0, 1, 2, 3)
          } else if (scenario == "duplicate" || scenario == "underflow") {
            wb(d, 0, 0, 0); wb(d, 1, 0, if (scenario == "duplicate") 0 else 1)
          }
          d.clock.step(); idle(d); d.clock.step()
        }
      }
    }
  }

  it should "match a task scoreboard under shuffled cross-cycle reports without early retirement" in {
    test(new AnsRobTestHarness(p, 4)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      start(d)
      for (i <- 0 until 4) enqueue(d, i, i, 6, 12)
      d.clock.step(); idle(d)
      for (i <- 0 until 2) enqueue(d, i, i + 4, 6, 12)
      d.clock.step(); idle(d)
      val expected                     = (for {
        member <- 0 until 6
        event  <- 0 until 2
      } yield (member, event)).toSet
      val remaining                    = scala.collection.mutable.Set.from(expected)
      val order                        = new scala.util.Random(23).shuffle(expected.toSeq)
      def accept(id: (Int, Int)): Unit =
        require(remaining.remove(id), "duplicate or unknown completion task")
      for (batch <- order.grouped(3)) {
        for ((id, port) <- batch.zipWithIndex) { accept(id); wb(d, port, id._1, id._2) }
        d.clock.step(); idle(d)
        d.io.debug.head.pendingWB.expect(remaining.size.U)
        if (remaining.nonEmpty) expectBlocked(d)
        else { expectBlocked(d); d.clock.step(); d.io.commits.commitValid(0).expect(true.B) }
        // The monitor rejects stale/unknown producer reports before sending them to the counter.
        intercept[IllegalArgumentException](accept(batch.head))
        intercept[IllegalArgumentException](accept((7, 0)))
      }
      remaining shouldBe empty
      d.io.csr.retiredInstr.expect(1.U)
    }
  }
}
