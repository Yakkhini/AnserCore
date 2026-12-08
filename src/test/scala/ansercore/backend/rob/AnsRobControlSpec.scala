package ansercore.backend.rob

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.Bundles._
import ansercore.backend.rename.AnsSnapshotGenerator
import ansercore.backend.issue.IssueTestUtils.zero

class AnsRobControlSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private val p = BundleParams()
  private val c = AnsRobParams.from(p)

  behavior of "AnsRobRab"
  it should "apply destination credits independently of ROB width, reserve capacity and replay forwards" in {
    test(new AnsRobRab(p, c)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      zero(d.io.enq); zero(d.io.startWalk)
      d.io.demand.poke(4.U); d.io.commitSize.poke(0.U)
      d.io.walkSize.poke(0.U); d.io.walkLast.poke(false.B)
      d.io.redirect.poke(false.B); d.io.recovering.poke(false.B); d.io.finish.poke(false.B)
      for (base <- 0 until (c.rabSize - 2 * c.renameWidth) by 4) {
        d.io.canAccept.expect(true.B)
        for (lane <- 0 until 4) {
          val e = d.io.enq(lane)
          e.valid.poke(true.B); e.bits.intWen.poke(true.B)
          e.bits.logicalDest.poke((lane + 1).U)
          e.bits.pdest.poke(((base + lane) % 128 + 1).U)
        }
        d.clock.step()
      }
      zero(d.io.enq)
      d.io.canAccept.expect(false.B)
      d.io.commitSize.poke(16.U)
      d.clock.step()
      d.io.commitSize.poke(0.U)
      d.io.pending.expect(16.U)
      // A redirect preserves committed-but-not-yet-applied mappings.
      d.io.redirect.poke(true.B); d.io.recovering.poke(true.B)
      d.io.rabCommits.commitValid.foreach(_.expect(false.B))
      d.clock.step()
      d.io.redirect.poke(false.B)
      for (base <- 0 until 16 by 4) {
        d.io.rabCommits.isWalk.expect(false.B)
        for (lane <- 0 until 4) {
          d.io.rabCommits.commitValid(lane).expect(true.B)
          d.io.rabCommits.info(lane).pdest.expect((base + lane + 1).U)
        }
        d.clock.step()
      }
      d.io.commitEnd.expect(true.B)
      d.io.startWalk.valid.poke(true.B); d.io.startWalk.bits.flag.poke(false.B); d.io.startWalk.bits.value.poke(16.U)
      d.clock.step()
      d.io.startWalk.valid.poke(false.B)
      d.io.walkSize.poke(9.U); d.io.walkLast.poke(true.B)
      d.clock.step()
      d.io.walkSize.poke(0.U); d.io.walkLast.poke(false.B)
      for (base <- Seq(0, 4, 8)) {
        d.io.rabCommits.isCommit.expect(false.B)
        for (lane <- 0 until 4) {
          d.io.rabCommits.walkValid(lane).expect((base + lane < 9).B)
          if (base + lane < 9) d.io.rabCommits.info(lane).pdest.expect((17 + base + lane).U)
        }
        d.clock.step()
      }
      d.io.walkEnd.expect(true.B)
      d.io.finish.poke(true.B); d.clock.step(); d.io.finish.poke(false.B)
      d.io.occupancy.expect(9.U)
      d.io.enqPtr.flag.expect(false.B); d.io.enqPtr.value.expect(25.U)
    }
  }

  it should "replay and truncate RAB entries across physical and flag wrap boundaries" in {
    test(new AnsRobRab(p, c)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      zero(d.io.enq); zero(d.io.startWalk)
      d.io.demand.poke(4.U); d.io.commitSize.poke(0.U); d.io.walkSize.poke(0.U)
      d.io.walkLast.poke(false.B); d.io.redirect.poke(false.B)
      d.io.recovering.poke(false.B); d.io.finish.poke(false.B)
      def enqueue(base: Int): Unit = {
        d.io.canAccept.expect(true.B)
        for (lane <- 0 until 4) {
          val req = d.io.enq(lane)
          req.valid.poke(true.B); req.bits.intWen.poke(true.B)
          req.bits.logicalDest.poke((lane + 1).U)
          req.bits.pdest.poke(((base + lane) % 128 + 1).U)
        }
        d.clock.step(); zero(d.io.enq)
      }
      // Pass both the physical RAB boundary and the 2x flag boundary.
      for (base <- 0 until (2 * c.rabSize - 4) by 4) {
        enqueue(base)
        d.io.commitSize.poke(4.U); d.clock.step(); d.io.commitSize.poke(0.U)
        for (lane <- 0 until 4) {
          d.io.rabCommits.commitValid(lane).expect(true.B)
          d.io.rabCommits.info(lane).pdest.expect(((base + lane) % 128 + 1).U)
        }
        d.clock.step(); d.io.occupancy.expect(0.U)
      }
      d.io.deqPtr.flag.expect(true.B); d.io.deqPtr.value.expect((c.rabSize - 4).U)
      enqueue(2 * c.rabSize - 4); enqueue(2 * c.rabSize)
      d.io.enqPtr.flag.expect(false.B); d.io.enqPtr.value.expect(4.U)
      d.io.occupancy.expect(8.U)
      d.io.redirect.poke(true.B); d.io.recovering.poke(true.B); d.clock.step()
      d.io.redirect.poke(false.B)
      d.io.startWalk.valid.poke(true.B)
      d.io.startWalk.bits.flag.poke(true.B); d.io.startWalk.bits.value.poke((c.rabSize - 4).U)
      d.clock.step(); d.io.startWalk.valid.poke(false.B)
      d.io.walkSize.poke(6.U); d.io.walkLast.poke(true.B); d.clock.step()
      d.io.walkSize.poke(0.U); d.io.walkLast.poke(false.B)
      for (base <- Seq(0, 4)) {
        for (lane <- 0 until 4) {
          d.io.rabCommits.walkValid(lane).expect((base + lane < 6).B)
          if (base + lane < 6) d.io.rabCommits.info(lane).pdest.expect(((2 * c.rabSize - 4 + base + lane) % 128 + 1).U)
        }
        d.clock.step()
      }
      d.io.walkEnd.expect(true.B)
      d.io.finish.poke(true.B); d.clock.step(); d.io.finish.poke(false.B)
      d.io.enqPtr.flag.expect(false.B); d.io.enqPtr.value.expect(2.U)
      d.io.occupancy.expect(6.U)
      d.io.recovering.poke(false.B); d.io.commitSize.poke(6.U); d.clock.step()
      d.io.commitSize.poke(0.U); d.clock.step(2)
      d.io.occupancy.expect(0.U)
      d.io.deqPtr.flag.expect(false.B); d.io.deqPtr.value.expect(2.U)
    }
  }

  behavior of "AnsRobSnapshot"
  it should "select only captured mature checkpoints, release committed slots and reuse a flushed suffix" in {
    test(new AnsRobSnapshot(p, c)) { d =>
      zero(d.io.create); zero(d.io.capture); zero(d.io.redirect); zero(d.io.deqPtr)
      d.io.recovering.poke(false.B)
      for (slot <- 0 until 4) {
        d.io.create.valid.poke(true.B)
        d.io.create.bits.slot.poke(slot.U); d.io.create.bits.robPtr.value.poke((slot * 16).U)
        d.clock.step(); d.io.create.valid.poke(false.B)
        d.io.capture.valid.poke(true.B); d.io.capture.bits.slot.poke(slot.U)
        d.io.capture.bits.robPtr.value.poke((slot * 16).U); d.io.capture.bits.rabPtr.value.poke((slot * 30).U)
        d.clock.step(); d.io.capture.valid.poke(false.B)
      }
      d.io.full.expect(true.B)
      d.io.redirect.valid.poke(true.B); d.io.redirect.bits.robIdx.poke(49.U)
      d.clock.step(); d.io.redirect.valid.poke(false.B)
      // Slot 3 has been captured, but its delayed RAT snapshot is not mature yet.
      d.io.selection.valid.expect(true.B); d.io.selection.bits.slot.expect(2.U)
      d.clock.step(2)
      d.io.redirect.valid.poke(true.B); d.io.redirect.bits.robIdx.poke(40.U)
      d.clock.step(); d.io.redirect.valid.poke(false.B)
      d.io.selection.bits.robPtr.flag.expect(false.B); d.io.selection.bits.robPtr.value.expect(32.U);
      d.io.selection.bits.rabPtr.flag.expect(false.B); d.io.selection.bits.rabPtr.value.expect(60.U)
      d.io.full.expect(false.B)
      d.io.create.valid.poke(true.B); d.io.create.bits.slot.poke(3.U); d.io.create.bits.robPtr.value.poke(40.U)
      d.clock.step(); d.io.create.valid.poke(false.B)
      d.io.full.expect(true.B)
      d.io.deqPtr.value.poke(17.U)
      d.io.control.snptDeq.expect(true.B)
      d.clock.step(2)
      d.io.control.snptDeq.expect(false.B)
      d.io.redirect.valid.poke(true.B); d.io.redirect.bits.robIdx.poke(32.U)
      d.io.redirect.bits.flushItself.poke(true.B)
      d.clock.step(); d.io.redirect.valid.poke(false.B)
      d.io.selection.valid.expect(false.B)
    }
  }

  it should "keep snapshot slots distinct from independently wrapping ROB and RAB positions" in {
    test(new AnsRobSnapshot(p, c)) { d =>
      zero(d.io.create); zero(d.io.capture); zero(d.io.redirect); zero(d.io.deqPtr)
      d.io.recovering.poke(false.B)
      def robPtr(ptr: AnsRobPtr, encoded: Int): Unit = {
        ptr.flag.poke(((encoded & 128) != 0).B); ptr.value.poke((encoded & 127).U)
      }
      def rabPtr(ptr: AnsRabPtr, encoded: Int): Unit = {
        ptr.flag.poke(((encoded & c.rabSize) != 0).B); ptr.value.poke((encoded & (c.rabSize - 1)).U)
      }
      for (n <- 0 until 12) {
        val slot = n                        % 4
        val rob  = (124 + 13 * n)           % 256
        val rab  = (c.rabSize - 4 + 61 * n) % (2 * c.rabSize)
        robPtr(d.io.deqPtr, rob)
        d.io.create.valid.poke(true.B); d.io.create.bits.slot.poke(slot.U)
        robPtr(d.io.create.bits.robPtr, rob)
        d.clock.step(); d.io.create.valid.poke(false.B)
        d.io.lastSnapshot.valid.expect(true.B); d.io.lastSnapshot.bits.slot.expect(slot.U)
        d.io.capture.valid.poke(true.B); d.io.capture.bits.slot.poke(slot.U)
        robPtr(d.io.capture.bits.robPtr, rob); rabPtr(d.io.capture.bits.rabPtr, rab)
        d.clock.step(); d.io.capture.valid.poke(false.B); d.clock.step(2)
        d.io.redirect.valid.poke(true.B); d.io.redirect.bits.robIdx.poke(rob.U)
        d.io.redirect.bits.flushItself.poke(false.B)
        d.clock.step(); d.io.redirect.valid.poke(false.B)
        d.io.selection.valid.expect(true.B); d.io.selection.bits.slot.expect(slot.U)
        d.io.selection.bits.robPtr.flag.expect(((rob & 128) != 0).B)
        d.io.selection.bits.robPtr.value.expect((rob & 127).U)
        d.io.selection.bits.rabPtr.flag.expect(((rab & c.rabSize) != 0).B)
        d.io.selection.bits.rabPtr.value.expect((rab & (c.rabSize - 1)).U)
        robPtr(d.io.deqPtr, (rob + 1) % 256)
        d.io.control.snptDeq.expect(true.B); d.clock.step()
        d.io.lastSnapshot.valid.expect(false.B)
      }
    }
  }

  behavior of "AnsSnapshotGenerator"
  it should "truncate a snapshot invalidated on the same cycle as delayed creation" in {
    test(new AnsSnapshotGenerator(UInt(8.W))) { d =>
      d.io.deq.poke(false.B); d.io.redirect.poke(false.B)
      d.io.enq.poke(true.B); d.io.enqData.poke(3.U)
      zero(d.io.flushVec); d.io.flushVec(0).poke(true.B)
      d.clock.step()
      d.io.enq.poke(false.B); zero(d.io.flushVec)
      d.io.empty.expect(true.B); d.io.enqIndex.expect(0.U)
      d.io.enq.poke(true.B); d.io.enqData.poke(4.U)
      d.clock.step(); d.io.enq.poke(false.B)
      d.io.enqIndex.expect(1.U); d.io.valids(0).expect(true.B)
    }
  }

  behavior of "AnsRobRedirect"
  it should "broadcast the oldest candidate, prefer precise traps on ties and reject stale branches" in {
    test(new AnsRobRedirect(p, c, 2)) { d =>
      d.io.preciseBoundaryPending.poke(false.B)
      zero(d.io.rob); zero(d.io.branches); zero(d.io.head); zero(d.io.tail)
      d.io.head.value.poke(120.U); d.io.tail.flag.poke(true.B); d.io.tail.value.poke(12.U)
      d.io.branches(0).valid.poke(true.B); d.io.branches(0).bits.robIdx.poke(132.U)
      d.io.branches(1).valid.poke(true.B); d.io.branches(1).bits.robIdx.poke(125.U)
      d.io.rob.valid.poke(true.B); d.io.rob.bits.robIdx.poke(125.U)
      d.io.rob.bits.flushItself.poke(true.B); d.io.rob.bits.target.poke(0x8000.U)
      d.clock.step()
      d.io.out.valid.expect(true.B); d.io.out.bits.target.expect(0x8000.U)
      d.io.control.bits.flushItself.expect(true.B)
      zero(d.io.rob)
      d.clock.step()
      d.io.out.valid.expect(false.B)
      d.io.branches(0).bits.robIdx.poke(119.U)
      d.io.branches(1).bits.robIdx.poke(141.U)
      d.clock.step()
      d.io.out.valid.expect(false.B)
    }
  }
  it should "withhold branch completion while the precise boundary owns its cancellation" in {
    test(new AnsRobRedirect(p, c, 1)) { d =>
      zero(d.io.rob); zero(d.io.branches); zero(d.io.head); zero(d.io.tail)
      d.io.tail.value.poke(2.U); d.io.preciseBoundaryPending.poke(true.B)
      d.io.branches(0).valid.poke(true.B); d.io.branches(0).bits.robIdx.poke(1.U)
      d.io.branchAccepted(0).expect(false.B); d.clock.step(); d.io.out.valid.expect(false.B)
      d.io.rob.valid.poke(true.B); d.io.rob.bits.robIdx.poke(1.U)
      d.io.rob.bits.flushItself.poke(true.B); d.io.rob.bits.target.poke(0x8000.U)
      d.io.robAccepted.expect(true.B); d.io.branchAccepted(0).expect(false.B)
      d.clock.step(); d.io.out.valid.expect(true.B)
      d.io.out.bits.isBranch.expect(false.B); d.io.control.bits.flushItself.expect(true.B)
    }
  }

  behavior of "AnsRobCommit"
  it should "wait for the selected event and query the singleton fault anchor" in {
    test(new AnsRobCommit(p, c)) { d =>
      zero(d.io.candidates); zero(d.io.oldestException); zero(d.io.consumed); zero(d.io.lineTag);
      d.io.lineValid.poke(true.B)
      d.io.blocked.poke(false.B); d.io.mmioBusy.poke(false.B); d.io.nonSpecBusy.poke(false.B)
      d.io.interruptPending.poke(false.B); d.io.wfiEvent.poke(false.B); d.io.criticalError.poke(false.B)
      val h = d.io.candidates(0)
      h.normalReady.poke(true.B); h.readyForFault.poke(true.B); h.valid.poke(true.B); h.allEnqueued.poke(true.B);

      h.retireCount.poke(1.U); h.needFlush.poke(true.B); h.ftqOffset.poke(5.U)
      d.io.commits.commitValid(0).expect(false.B); d.io.boundary.valid.expect(false.B)
      d.io.oldestException.valid.poke(true.B)
      d.io.oldestException.bits.exceptionBits.poke((1 << ExceptionBits.loadAccessFault).U)
      d.io.oldestException.bits.trapValue.poke(0x111.U)
      d.io.boundary.valid.expect(true.B); d.io.boundary.bits.trapValue.expect(0x111.U)
      d.io.boundary.bits.cause.expect(5.U); d.io.pcQuery.bits.ftqOffset.expect(5.U)
      d.io.pcQuery.bits.successor.expect(false.B)
      d.io.oldestException.bits.robIdx.poke(1.U); d.io.boundary.valid.expect(false.B)
    }
  }
  it should "retire a resolved successor before the interrupt boundary and block younger entries" in {
    test(new AnsRobCommit(p, c)) { d =>
      zero(d.io.candidates); zero(d.io.oldestException); zero(d.io.consumed); zero(d.io.lineTag);
      d.io.lineValid.poke(true.B)
      d.io.blocked.poke(false.B); d.io.mmioBusy.poke(false.B); d.io.nonSpecBusy.poke(false.B)
      d.io.interruptPending.poke(true.B); d.io.wfiEvent.poke(false.B); d.io.criticalError.poke(false.B)
      for (i <- 0 until 2) {
        val h = d.io.candidates(i)
        h.normalReady.poke(true.B); h.readyForFault.poke(true.B); h.valid.poke(true.B); h.allEnqueued.poke(true.B);

      }
      d.io.candidates(0).normalReady.poke(false.B)
      d.io.commits.commitValid(0).expect(false.B)
      d.io.candidates(0).normalReady.poke(true.B)
      d.io.commits.commitValid(0).expect(true.B); d.io.commits.commitValid(1).expect(false.B)
      d.io.boundary.valid.expect(true.B); d.io.boundary.bits.flushStartRobIdx.expect(1.U)
      d.io.pcQuery.valid.expect(true.B); d.io.pcQuery.bits.successor.expect(true.B)
      d.io.nonSpecBusy.poke(true.B); d.io.commits.commitValid.foreach(_.expect(false.B))
    }
  }
}
