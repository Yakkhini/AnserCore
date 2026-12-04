package ansercore.backend.rename

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.issue.IssueTestUtils.zero

class AnsFreeListPtrSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "FreeList circular pointers"

  for (integer <- Seq(true, false)) {
    it should s"recycle and restore ${if (integer) 180 else 128}-slot free-list positions across wraps" in {
      val generator: () => AnsBaseFreeList =
        if (integer) () => new AnsMEFreeList() else () => new AnsStdFreeList()
      test(generator()) { d =>
        d.io.redirect.poke(false.B); d.io.walk.poke(false.B); d.io.doAllocate.poke(false.B)
        zero(d.io.allocateReq); zero(d.io.walkReq); zero(d.io.freeReq); zero(d.io.freePhyReg)
        zero(d.io.commit); zero(d.io.snpt)
        d.clock.step(3)
        val initial   = if (integer) (1 until 180).toVector else (32 until 160).toVector
        var available = initial
        for (_ <- 0 until 150) {
          val allocated = available.take(4)
          d.io.canAllocate.expect(true.B)
          for (lane <- 0 until 4) {
            d.io.allocateReq(lane).poke(true.B)
            d.io.allocatePhyReg(lane).expect(allocated(lane).U)
            d.io.commit.commitValid(lane).poke(true.B)
            d.io.commit.info(lane).rfWen.poke(integer.B)
            d.io.commit.info(lane).fpWen.poke((!integer).B)
          }
          d.io.commit.isCommit.poke(true.B); d.io.doAllocate.poke(true.B)
          d.clock.step()
          d.io.doAllocate.poke(false.B); zero(d.io.allocateReq); zero(d.io.commit)
          d.io.debugFreeCount.expect((initial.size - 4).U)
          for (lane <- 0 until 4) {
            d.io.freeReq(lane).poke(true.B); d.io.freePhyReg(lane).poke(allocated(lane).U)
          }
          d.clock.step(); zero(d.io.freeReq)
          available = available.drop(4) ++ allocated
          d.io.debugFreeCount.expect(initial.size.U)
        }
        // Snapshot slot zero saves the current free-list cursor, not index zero of the free list.
        d.io.snpt.snptEnq.poke(true.B); d.clock.step(); d.io.snpt.snptEnq.poke(false.B)
        d.io.snapshotValids(0).expect(true.B)
        for (_ <- 0 until 2) {
          d.io.allocateReq.foreach(_.poke(true.B)); d.io.doAllocate.poke(true.B); d.clock.step()
        }
        d.io.doAllocate.poke(false.B); zero(d.io.allocateReq)
        d.io.debugFreeCount.expect((initial.size - 8).U)
        d.io.snpt.useSnpt.poke(true.B); d.io.snpt.snptSelect.poke(0.U)
        d.io.redirect.poke(true.B); d.clock.step(); d.io.redirect.poke(false.B); d.clock.step(2)
        d.io.debugFreeCount.expect(initial.size.U)
        // Replay two surviving allocations, then check the next normal allocation starts after them.
        d.io.walk.poke(true.B); d.io.doAllocate.poke(true.B)
        d.io.walkReq(0).poke(true.B); d.io.walkReq(1).poke(true.B)
        d.clock.step(); d.io.walk.poke(false.B); d.io.doAllocate.poke(false.B); zero(d.io.walkReq)
        d.io.debugFreeCount.expect((initial.size - 2).U)
        d.io.allocateReq.foreach(_.poke(true.B))
        for (lane <- 0 until 4) d.io.allocatePhyReg(lane).expect(available(lane + 2).U)
      }
    }
  }
}
