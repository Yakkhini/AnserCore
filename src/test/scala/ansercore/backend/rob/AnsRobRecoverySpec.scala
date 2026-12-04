package ansercore.backend.rob

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.Bundles._
import ansercore.backend.AnsSnapshotPoint
import ansercore.backend.rename._
import ansercore.backend.dispatch.AnsRenamePipeDispatch
import ansercore.backend.issue.IssueTestUtils.zero

/** Real Rename/RAT/FreeLists and rename pipeline; execution and dispatch readiness are driven by the test. */
private class RobRecoveryHarness(val p: BundleParams = BundleParams()) extends Module {
  val c         = AnsRobParams.from(p, 4)
  val io        = IO(new Bundle {
    val in         = Vec(4, Flipped(Decoupled(new DecodedInst(p))))
    val writeback  = Input(Vec(4, Valid(new AnsRobWriteback(p))))
    val redirect   = Input(Valid(new AnsRenameRedirect(p)))
    val dispatch   = Input(Bool())
    val holdCommit = Input(Bool())
    val renamed    = Output(Vec(4, Valid(new DynInst(p))))
    val arch       = Output(Vec(32, UInt(p.physicalRegWidth.W)))
    val spec       = Output(Vec(32, UInt(p.physicalRegWidth.W)))
    val fpSpec     = Output(Vec(32, UInt(p.physicalRegWidth.W)))
    val intFree    = Output(UInt(8.W))
    val fpFree     = Output(UInt(8.W))
    val debug      = Output(new AnsRobDebugIO(p, c))
    val commits    = Output(new AnsRobCommitIO(p, c))
    val selection  = Output(Valid(new AnsSnapshotPoint(p, c)))
  })
  val rename    = Module(new AnsRename(p, phasedRecovery = true))
  val pipe      = Module(new AnsRenamePipeDispatch(p))
  val rob       = Module(new AnsRob(p, 4))
  val snapshots = Module(new AnsRobSnapshot(p, c))
  rename.io.in                  <> io.in
  rename.io.fusionInfo          := 0.U.asTypeOf(rename.io.fusionInfo)
  rename.io.intReadPorts        := 0.U.asTypeOf(rename.io.intReadPorts)
  rename.io.fpReadPorts         := 0.U.asTypeOf(rename.io.fpReadPorts)
  rename.io.redirect            := io.redirect
  rename.io.recovering          := rob.io.recovering
  rename.io.restore             := rob.io.restore
  rename.io.rabCommits          := rob.io.rabCommits
  rename.io.snpt                := snapshots.io.control
  rename.io.lastSnapshot        := snapshots.io.lastSnapshot
  rename.io.snptIsFull          := snapshots.io.full
  snapshots.io.create           := rename.io.snapshotCreated
  snapshots.io.capture          := rob.io.snapshotCapture
  snapshots.io.redirect         := io.redirect
  snapshots.io.deqPtr           := rob.io.robDeqPtr
  snapshots.io.recovering       := rob.io.recovering
  rob.io.snapshotRestore        := snapshots.io.selection
  rob.io.restoreDone            := rename.io.restoreDone
  rob.io.walkApplied            := rename.io.walkApplied
  rob.io.redirectIn             := io.redirect
  rob.io.writeback.zip(io.writeback).foreach { case (d, s) => d := s }
  rob.io.pcRead.foreach { r => r.valid := false.B; r.ftqPtr := 0.U.asTypeOf(r.ftqPtr); r.ftqOffset := 0.U }
  rob.io.lsq.mmioBusy           := false.B
  rob.io.csr.interrupt          := 0.U.asTypeOf(rob.io.csr.interrupt)
  rob.io.csr.trap.ready         := true.B
  rob.io.csr.target.valid       := false.B
  rob.io.csr.target.bits        := 0.U.asTypeOf(rob.io.csr.target.bits)
  rob.io.bootPc                 := 0.U.asTypeOf(rob.io.bootPc)
  rob.io.nonSpecBusy            := false.B
  rob.io.flushAccepted          := true.B
  rob.io.csr.wfiEvent           := false.B
  rob.io.csr.criticalErrorState := io.holdCommit
  pipe.io.in                    <> rename.io.out
  pipe.io.flush                 := io.redirect.valid
  pipe.io.outAllFire            := pipe.io.out.map(p => !p.valid || p.ready).reduce(_ && _)
  for (lane <- 0 until 4) {
    val out = pipe.io.out(lane)
    rob.io.enq.needAlloc(lane)             := out.valid
    out.ready                              := io.dispatch && rob.io.enq.canAcceptForDispatch
    rob.io.enq.req(lane).valid             := out.fire
    rob.io.enq.req(lane).bits.fromDyn(out.bits)
    rob.io.enq.probe(lane).valid           := out.valid
    rob.io.enq.probe(lane).bits.ftqPtr     := out.bits.ftqPtr
    rob.io.enq.probe(lane).bits.base       := out.bits.pc - (out.bits.ftqOffset << 1)
    rob.io.enq.probe(lane).bits.needTarget := FuType.isControlFlow(out.bits.fuType)
    rob.io.enq.probe(lane).bits.first      := out.bits.robUopIdx === 0.U
    io.renamed(lane).valid                 := rename.io.out(lane).fire
    io.renamed(lane).bits                  := rename.io.out(lane).bits
  }
  io.arch                       := rename.io.debugIntRat
  io.spec                       := rename.io.debugIntSpec
  io.fpSpec                     := rename.io.debugFpSpec
  io.intFree                    := rename.io.debugIntFreeCount
  io.fpFree                     := rename.io.debugFpFreeCount
  io.debug                      := rob.io.debug
  io.commits                    := rob.io.commits
  io.selection                  := snapshots.io.selection
}

class AnsRobRecoverySpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "ROB/Rename recovery"
  for (width <- Seq(4, 8)) {
    it should s"drain committed mappings before snapshot restore, replay survivors and reclaim an undispatched group with $width retirement lanes" in {
      test(new RobRecoveryHarness(BundleParams(commitWidth = width))).withAnnotations(Seq(VerilatorBackendAnnotation)) {
        d =>
          d.io.in.foreach { p => p.valid.poke(false.B); zero(p.bits) }
          zero(d.io.writeback); zero(d.io.redirect)
          d.io.dispatch.poke(true.B); d.io.holdCommit.poke(true.B)
          d.clock.step(5)
          val initialIntFree = d.io.intFree.peek().litValue
          val initialFpFree  = d.io.fpFree.peek().litValue
          def group(dests: Seq[Int], compress: Boolean = false, branch: Boolean = false, fp: Boolean = false)
            : Seq[Int]       = {
            for (lane <- 0 until 4) {
              val p = d.io.in(lane)
              zero(p.bits); p.valid.poke((lane < dests.size).B)
              if (lane < dests.size) {
                p.bits.logicalDest.poke(dests(lane).U)
                p.bits.intWen.poke((!fp).B); p.bits.fpWen.poke(fp.B)
                p.bits.fuType.poke((if (branch && lane == 0) FuType.jmp else FuType.alu).U)
                p.bits.fuOpType.poke(ALUOpType.add)
                p.bits.canRobCompress.poke(compress.B)
                p.bits.retireCount.poke(1.U)
                p.bits.ftqOffset.poke((lane * 2).U); p.bits.commitFtqOffset.poke((lane * 2).U);
                p.bits.pc.poke((0x1000 + lane * 4).U); p.bits.nextPc.poke((0x1004 + lane * 4).U)
              }
            }
            var waited = 0
            while (!d.io.in(0).ready.peek().litToBoolean && waited < 30) { d.clock.step(); waited += 1 }
            waited should be < 30
            val pdests = dests.indices.map(i => d.io.renamed(i).bits.pdest.peek().litValue.toInt)
            d.clock.step()
            d.io.in.foreach(_.valid.poke(false.B))
            d.clock.step(2)
            pdests
          }
          val committed      = (0 until 4).map { entry =>
            val pdests = group(Seq(1, 2, 3, 4), compress = true)
            for (port <- 0 until 4) {
              d.io.writeback(port).valid.poke(true.B)
              d.io.writeback(port).bits.robIdx.poke(entry.U)
              d.io.writeback(port).bits.robUopIdx.poke(port.U)
            }
            d.clock.step(); zero(d.io.writeback); d.clock.step()
            pdests
          }
          val survivors      = group(Seq(5, 6), branch = true)
          group(Seq(5, 6, 7, 8))
          // This FP group modifies speculative rename state but never reaches ROB/RAB.
          d.io.dispatch.poke(false.B)
          group(Seq(1, 2), fp = true)
          d.io.holdCommit.poke(false.B)
          for (lane <- 0 until width) d.io.commits.commitValid(lane).expect((lane < 4).B)
          d.clock.step()
          d.io.debug.rabPending.expect(16.U)
          d.io.redirect.valid.poke(true.B); d.io.redirect.bits.robIdx.poke(5.U)
          d.clock.step(); d.io.redirect.valid.poke(false.B)
          d.io.selection.valid.expect(true.B); d.io.selection.bits.robPtr.flag.expect(false.B);
          d.io.selection.bits.robPtr.value.expect(4.U)
          var cycles         = 0
          while (d.io.debug.recovering.peek().litToBoolean && cycles < 100) { d.clock.step(); cycles += 1 }
          cycles should be < 100
          for (i <- 0 until 4) {
            d.io.arch(i + 1).expect(committed.last(i).U)
            d.io.spec(i + 1).expect(committed.last(i).U)
          }
          d.io.spec(5).expect(survivors(0).U); d.io.spec(6).expect(survivors(1).U)
          d.io.spec(7).expect(0.U); d.io.spec(8).expect(0.U)
          d.io.fpSpec(1).expect(1.U); d.io.fpSpec(2).expect(2.U)
          d.io.intFree.expect((initialIntFree - 6).U)
          d.io.fpFree.expect(initialFpFree.U)
          d.io.debug.occupancy.expect(2.U); d.io.debug.rabOccupancy.expect(2.U)
          // Older redirect removes the checkpoint itself and falls back to architectural state.
          d.io.redirect.valid.poke(true.B); d.io.redirect.bits.robIdx.poke(4.U)
          d.io.redirect.bits.flushItself.poke(true.B)
          d.clock.step(); d.io.redirect.valid.poke(false.B)
          d.io.selection.valid.expect(false.B)
          cycles = 0
          while (d.io.debug.recovering.peek().litToBoolean && cycles < 100) { d.clock.step(); cycles += 1 }
          cycles should be < 100
          d.io.spec(5).expect(0.U); d.io.spec(6).expect(0.U)
          d.io.intFree.expect((initialIntFree - 4).U)
          d.io.debug.occupancy.expect(0.U); d.io.debug.rabOccupancy.expect(0.U)
          d.io.dispatch.poke(true.B)
          group(Seq(5))
          d.io.debug.occupancy.expect(1.U)
      }
    }
  }
}
