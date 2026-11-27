package ansercore.backend.rob

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import ansercore.backend.Bundles._

private class AnsRobPtrProbe(val config: AnsRobParams) extends Module {
  val io     = IO(new Bundle {
    val in          = Input(UInt(config.ptrWidth.W))
    val target      = Input(UInt(config.ptrWidth.W))
    val flushItself = Input(Bool())
    val next        = Output(UInt(config.ptrWidth.W))
    val lineHead    = Output(UInt(config.ptrWidth.W))
    val bank        = Output(UInt(config.bankAddrWidth.W))
    val row         = Output(UInt(config.rowAddrWidth.W))
    val after       = Output(Bool())
    val before      = Output(Bool())
    val flush       = Output(Bool())
  })
  val ptr    = AnsRobPtr.fromUInt(io.in, config)
  val target = AnsRobPtr.fromUInt(io.target, config)
  io.next     := ptr.next.asUInt
  io.lineHead := ptr.lineHeadPtr.asUInt
  io.bank     := ptr.bank
  io.row      := ptr.row
  io.after    := ptr.isAfter(target)
  io.before   := ptr.isBefore(target)
  io.flush    := ptr.needFlush(target, io.flushItself)
}

class AnsRobSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private val params = BundleParams()
  private val config = AnsRobParams.from(params)

  private def zero(data: Data): Unit = data match {
    case b: Bool   => b.poke(false.B)
    case u: UInt   => u.poke(0.U)
    case v: Vec[_] => v.foreach(zero)
    case b: Bundle => b.elements.values.foreach(zero)
    case other     => fail(s"unsupported test input: $other")
  }

  private def idle(dut: AnsRob): Unit = {
    zero(dut.io.enq.needAlloc)
    zero(dut.io.enq.req)
    zero(dut.io.snapshotRestore)
    dut.io.restoreDone.poke(false.B)
    dut.io.walkApplied.poke(true.B)
    zero(dut.io.redirectIn)
    zero(dut.io.writeback)
    dut.io.lsq.mmioBusy.poke(false.B)
    dut.io.csr.intrBitSet.poke(false.B)
    dut.io.csr.trapTarget.poke(0.U)
    dut.io.csr.wfiEvent.poke(false.B)
    dut.io.csr.criticalErrorState.poke(false.B)
  }

  private def resetRob(dut: AnsRob): Unit = {
    idle(dut)
    dut.reset.poke(true.B)
    dut.clock.step()
    dut.reset.poke(false.B)
  }

  private def enqueue(dut: AnsRob, lane: Int, index: Int, size: Int = 1): Unit = {
    dut.io.enq.needAlloc(lane).poke(true.B)
    val req = dut.io.enq.req(lane)
    req.valid.poke(true.B)
    req.bits.robIdx.poke(index.U)
    req.bits.instr.poke((lane + 1).U)
    req.bits.pc.poke((0x1000 + lane * 4).U)
    req.bits.nextPc.poke((0x1004 + lane * 4).U)
    req.bits.retireCount.poke(1.U)
    req.bits.robUopIdx.poke(0.U)
    req.bits.logicalDest.poke((lane + 1).U)
    req.bits.pdest.poke((index % 64 + lane + 1).U)
    req.bits.ftqOffset.poke(lane.U)
    req.bits.commitFtqOffset.poke(lane.U)
    req.bits.instrSize.poke(size.U)
    req.bits.intWen.poke(true.B)
    req.bits.fuType.poke(FuType.alu)
  }

  private def expectNoRetirement(dut: AnsRob): Unit = {
    dut.io.commits.commitValid.foreach(_.expect(false.B))
    dut.io.commits.walkValid.foreach(_.expect(false.B))
    dut.io.rabCommits.commitValid.foreach(_.expect(false.B))
    dut.io.rabCommits.walkValid.foreach(_.expect(false.B))
    dut.io.flushOut.valid.expect(false.B)
    dut.io.exception.valid.expect(false.B)
    dut.io.csr.fflags.valid.expect(false.B)
    dut.io.csr.retiredInstr.expect(0.U)
    dut.io.lsq.commit.expect(false.B)
  }

  behavior of "AnsRobParams"

  it should "reject dimensions unsupported by the pointer and backend interfaces" in {
    intercept[IllegalArgumentException](AnsRobParams(robSize = 96))
    intercept[IllegalArgumentException](AnsRobParams(bankCount = 1))
    intercept[IllegalArgumentException](AnsRobParams(walkWidth = 4))
    intercept[IllegalArgumentException](AnsRobParams.from(params.copy(robIndexWidth = 9)))
    intercept[IllegalArgumentException](AnsRobParams.from(params.copy(renameWidth = 8)))
    config.bankEntries shouldBe 16
    config.ptrWidth shouldBe 8
  }

  behavior of "AnsRobPtr"

  it should "wrap, align bank lines and compare ages across the ring boundary" in {
    test(new AnsRobPtrProbe(config)) { dut =>
      dut.io.target.poke(127.U)
      dut.io.flushItself.poke(false.B)
      dut.io.in.poke(127.U)
      dut.io.next.expect(128.U)
      dut.io.lineHead.expect(120.U)
      dut.io.bank.expect(7.U)
      dut.io.row.expect(15.U)
      dut.io.after.expect(false.B)
      dut.io.before.expect(false.B)
      dut.io.flush.expect(false.B)
      dut.io.flushItself.poke(true.B)
      dut.io.flush.expect(true.B)
      dut.io.in.poke(128.U)
      dut.io.after.expect(true.B)
      dut.io.before.expect(false.B)
      dut.io.flush.expect(true.B)
      dut.io.in.poke(126.U)
      dut.io.after.expect(false.B)
      dut.io.before.expect(true.B)
      dut.io.flush.expect(false.B)
      dut.io.in.poke(255.U)
      dut.io.next.expect(0.U)
      dut.io.lineHead.expect(248.U)
      dut.io.in.poke(0.U)
      dut.io.target.poke(255.U)
      dut.io.after.expect(true.B)
      dut.io.before.expect(false.B)
    }
  }

  behavior of "AnsRobBank"

  it should "store independent rows and give a new allocation priority over a clear" in {
    test(new AnsRobBank(params, config)) { dut =>
      zero(dut.io.writeback)
      zero(dut.io.redirect)
      zero(dut.io.clear)
      zero(dut.io.writeData)
      dut.io.writeAddr.poke(0.U)
      dut.io.readAddr.poke(0.U)
      dut.reset.poke(true.B)
      dut.clock.step()
      dut.reset.poke(false.B)
      dut.io.readData.valid.expect(false.B)
      for (row <- Seq(0, 7, 15)) {
        dut.io.writeAddr.poke(row.U)
        dut.io.writeData.valid.poke(true.B)
        dut.io.writeData.bits.valid.poke(true.B)
        dut.io.writeData.bits.pc.poke((0x2000 + row * 4).U)
        dut.clock.step()
      }
      dut.io.writeData.valid.poke(false.B)
      for (row <- Seq(0, 7, 15)) {
        dut.io.readAddr.poke(row.U)
        dut.io.readData.valid.expect(true.B)
        dut.io.readData.pc.expect((0x2000 + row * 4).U)
      }
      dut.io.clear(15).poke(true.B)
      dut.clock.step()
      dut.io.readData.valid.expect(false.B)
      dut.io.writeAddr.poke(15.U)
      dut.io.writeData.valid.poke(true.B)
      dut.io.writeData.bits.pc.poke(0x3000.U)
      dut.clock.step()
      dut.io.readData.valid.expect(true.B)
      dut.io.updateData.pc.expect(0x3000.U)
      dut.io.readAddr.poke(7.U)
      dut.io.readData.valid.expect(true.B)
    }
  }

  private def complete(dut: AnsRob, port: Int, index: Int, member: Int = 0, data: Boolean = false): Unit = {
    val wb = dut.io.writeback(port)
    wb.valid.poke(true.B)
    wb.bits.robIdx.poke(index.U)
    wb.bits.robUopIdx.poke(member.U)
    wb.bits.storeData.poke(data.B)
  }

  private def recover(dut: AnsRob, target: Int, itself: Boolean): Seq[Int] = {
    idle(dut)
    dut.io.redirectIn.valid.poke(true.B)
    dut.io.redirectIn.bits.robIdx.poke(target.U)
    dut.io.redirectIn.bits.flushItself.poke(itself.B)
    dut.io.enq.canAcceptForDispatch.expect(false.B)
    dut.clock.step()
    idle(dut)
    val walked           = scala.collection.mutable.ArrayBuffer.empty[Int]
    var cycles           = 0
    var restoreCountdown = -1
    while (dut.io.recovering.peek().litToBoolean && cycles < 100) {
      dut.io.commits.commitValid.foreach(_.expect(false.B))
      if (dut.io.restore.peek().litToBoolean) restoreCountdown = 3
      dut.io.restoreDone.poke((restoreCountdown == 0).B)
      if (restoreCountdown >= 0) restoreCountdown -= 1
      for (i <- 0 until 4 if dut.io.rabCommits.walkValid(i).peek().litToBoolean)
        walked += dut.io.rabCommits.info(i).pdest.peek().litValue.toInt
      dut.clock.step()
      cycles += 1
    }
    cycles should be < 100
    dut.io.restoreDone.poke(false.B)
    walked.toSeq
  }

  behavior of "AnsRob"

  it should "reserve dispatch capacity and release entries through an ordered completion prefix" in {
    test(new AnsRob(params, 4)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      resetRob(dut)
      for (base <- 0 until 120 by 4) {
        idle(dut)
        for (lane <- 0 until 4) enqueue(dut, lane, base + lane)
        dut.io.enq.canAcceptForDispatch.expect(true.B)
        dut.clock.step()
      }
      idle(dut)
      for (lane <- 0 until 4) enqueue(dut, lane, 120 + lane)
      dut.io.enq.canAcceptForDispatch.expect(false.B)
      dut.io.debug.occupancy.expect(120.U)
      idle(dut)
      complete(dut, 0, 2)
      complete(dut, 1, 3)
      dut.clock.step()
      idle(dut)
      dut.io.commits.commitValid.foreach(_.expect(false.B))
      complete(dut, 0, 0)
      complete(dut, 1, 1)
      dut.clock.step()
      idle(dut)
      dut.io.commits.commitValid.foreach(_.expect(true.B))
      dut.io.csr.retiredInstr.expect(4.U)
      dut.clock.step()
      dut.io.debug.occupancy.expect(116.U)
      dut.io.rabCommits.commitValid.foreach(_.expect(true.B))
      dut.clock.step()
      dut.io.debug.rabOccupancy.expect(116.U)
    }
  }

  it should "merge split compressed groups and independent same-cycle member completions" in {
    test(new AnsRob(params, 4)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      resetRob(dut)
      enqueue(dut, 0, 0, 3)
      enqueue(dut, 1, 0, 3)
      dut.io.enq.req(1).bits.robUopIdx.poke(1.U)
      dut.io.enq.req(1).bits.eliminatedMove.poke(true.B)
      dut.clock.step()
      idle(dut)
      complete(dut, 0, 0)
      dut.clock.step()
      idle(dut)
      dut.io.commits.commitValid.foreach(_.expect(false.B))
      enqueue(dut, 0, 0, 3)
      dut.io.enq.req(0).bits.robUopIdx.poke(2.U)
      dut.io.enq.req(0).bits.commitFtqOffset.poke(6.U)
      dut.io.enq.req(0).bits.retireCount.poke(2.U)
      dut.clock.step()
      idle(dut)
      dut.io.debug.head.received.expect(7.U)
      dut.io.debug.head.expected.expect(17.U)
      dut.io.debug.head.completed.expect(1.U)
      complete(dut, 0, 0, 2)
      dut.io.writeback(0).bits.writeFflags.poke(true.B)
      dut.io.writeback(0).bits.fflags.poke(5.U)
      dut.clock.step()
      idle(dut)
      dut.io.commits.commitValid(0).expect(true.B)
      dut.io.commits.info(0).realDestSize.expect(3.U)
      dut.io.commits.info(0).ftqOffset.expect(6.U)
      dut.io.csr.retiredInstr.expect(4.U)
      dut.io.csr.fflags.bits.expect(5.U)
      dut.clock.step()
      dut.io.rabCommits.commitValid.take(3).foreach(_.expect(true.B))
      dut.io.rabCommits.commitValid(3).expect(false.B)
    }
  }

  it should "require both store events, one atomic event and final load completion" in {
    test(new AnsRob(params, 4)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      resetRob(dut)
      for (lane <- 0 until 3) enqueue(dut, lane, lane)
      dut.io.enq.req(0).bits.fuType.poke(FuType.stu.U)
      dut.io.enq.req(0).bits.commitType.poke(CommitType.store.U)
      dut.io.enq.req(0).bits.intWen.poke(false.B)
      dut.io.enq.req(1).bits.fuType.poke(FuType.mou.U)
      dut.io.enq.req(1).bits.commitType.poke(CommitType.atomic.U)
      dut.io.enq.req(2).bits.fuType.poke(FuType.ldu.U)
      dut.io.enq.req(2).bits.commitType.poke(CommitType.load.U)
      dut.clock.step()
      idle(dut)
      complete(dut, 0, 0, data = true)
      complete(dut, 1, 1)
      complete(dut, 2, 2)
      dut.clock.step()
      idle(dut)
      dut.io.commits.commitValid.foreach(_.expect(false.B))
      complete(dut, 0, 0)
      dut.clock.step()
      idle(dut)
      dut.io.commits.commitValid.take(3).foreach(_.expect(true.B))
      dut.io.lsq.lcommit.expect(2.U)
      dut.io.lsq.scommit.expect(2.U)
      dut.clock.step()
      dut.io.enq.isEmpty.expect(true.B)
    }
  }

  it should "trap only the oldest fault, cancel an unfinished store and distinguish replay from flush-after" in {
    test(new AnsRob(params, 2)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      resetRob(dut)
      enqueue(dut, 0, 0)
      enqueue(dut, 1, 1)
      dut.io.enq.req(1).bits.fuType.poke(FuType.stu.U)
      dut.clock.step()
      idle(dut)
      complete(dut, 0, 1)
      dut.io.writeback(0).bits.exceptionBits.poke(128.U)
      dut.io.writeback(0).bits.trapValue.poke(0xdead.U)
      dut.clock.step()
      idle(dut)
      dut.io.flushOut.valid.expect(false.B)
      complete(dut, 0, 0)
      dut.clock.step()
      idle(dut)
      dut.io.commits.commitValid(0).expect(true.B)
      dut.io.commits.commitValid(1).expect(false.B)
      dut.clock.step()
      dut.io.csr.trapTarget.poke(0x8000.U)
      dut.io.exception.valid.expect(true.B)
      dut.io.exception.bits.causeAddress.expect(0xdead.U)
      dut.io.flushOut.bits.target.expect(0x8000.U)
      dut.io.flushOut.bits.flushItself.expect(true.B)
      recover(dut, 1, itself = true) shouldBe empty
      dut.io.debug.occupancy.expect(0.U)

      enqueue(dut, 0, 1)
      dut.clock.step()
      idle(dut)
      complete(dut, 0, 1)
      dut.io.writeback(0).bits.replayInst.poke(true.B)
      dut.clock.step()
      idle(dut)
      dut.io.exception.valid.expect(false.B)
      dut.io.flushOut.valid.expect(true.B)
      dut.io.flushOut.bits.target.expect(0x1000.U)
      dut.io.commits.commitValid(0).expect(false.B)
      recover(dut, 1, itself = true)

      enqueue(dut, 0, 1)
      dut.io.enq.req(0).bits.nextPc.poke(0x1002.U)
      dut.clock.step()
      idle(dut)
      complete(dut, 0, 1)
      dut.io.writeback(0).bits.flushPipe.poke(true.B)
      dut.clock.step()
      idle(dut)
      dut.io.flushOut.bits.target.expect(0x1002.U)
      dut.io.flushOut.bits.flushItself.expect(false.B)
      dut.io.commits.commitValid(0).expect(true.B)
      dut.clock.step()
      recover(dut, 1, itself = false)
      dut.io.debug.occupancy.expect(0.U)
    }
  }

  it should "honor interrupt, MMIO, WFI and critical-error boundaries" in {
    test(new AnsRob(params)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      resetRob(dut)
      enqueue(dut, 0, 0)
      dut.clock.step()
      idle(dut)
      dut.io.csr.intrBitSet.poke(true.B)
      dut.io.csr.trapTarget.poke(0x9000.U)
      dut.io.exception.valid.expect(true.B)
      dut.io.exception.bits.isInterrupt.expect(true.B)
      dut.io.flushOut.bits.target.expect(0x9000.U)
      recover(dut, 0, itself = true)
      enqueue(dut, 0, 0)
      dut.io.enq.req(0).bits.fuType.poke(FuType.csr.U)
      dut.io.enq.req(0).bits.fuOpType.poke(CSROpType.wfi)
      dut.clock.step()
      idle(dut)
      complete(dut, 0, 0)
      dut.clock.step()
      idle(dut)
      dut.io.commits.commitValid(0).expect(false.B)
      dut.io.csr.wfiEvent.poke(true.B)
      dut.io.commits.commitValid(0).expect(true.B)
      dut.clock.step()
      idle(dut)
      enqueue(dut, 0, 1)
      dut.clock.step()
      idle(dut)
      complete(dut, 0, 1)
      dut.io.writeback(0).bits.mmio.poke(true.B)
      dut.clock.step()
      idle(dut)
      dut.io.lsq.mmioBusy.poke(true.B)
      dut.io.commits.commitValid(0).expect(false.B)
      dut.clock.step()
      dut.io.lsq.mmioBusy.poke(false.B)
      dut.io.csr.criticalErrorState.poke(true.B)
      dut.io.commits.commitValid(0).expect(false.B)
      dut.io.csr.criticalErrorState.poke(false.B)
      dut.io.commits.commitValid(0).expect(true.B)
    }
  }

  it should "replay surviving mappings and discard late younger writeback on repeated redirects" in {
    test(new AnsRob(params, 4)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      resetRob(dut)
      for (base <- 0 until 12 by 4) {
        idle(dut)
        for (lane <- 0 until 4) enqueue(dut, lane, base + lane)
        dut.clock.step()
      }
      val expected = (0 until 8).map(i => i % 64 + i % 4 + 1)
      recover(dut, 7, itself = false) shouldBe expected
      dut.io.debug.occupancy.expect(8.U)
      dut.io.debug.rabOccupancy.expect(8.U)
      idle(dut)
      complete(dut, 0, 10)
      dut.clock.step()
      idle(dut)
      dut.io.redirectIn.valid.poke(true.B)
      dut.io.redirectIn.bits.robIdx.poke(6.U)
      dut.clock.step()
      idle(dut)
      var waiting  = 0
      while (!dut.io.commits.isWalk.peek().litToBoolean && waiting < 30) {
        dut.io.restoreDone.poke(true.B)
        dut.clock.step()
        waiting += 1
      }
      waiting should be < 30
      dut.clock.step(2) // A newer redirect interrupts RAB with an outstanding walk budget.
      recover(dut, 3, itself = false) shouldBe expected.take(4)
      dut.io.debug.occupancy.expect(4.U)
      dut.io.debug.rabOccupancy.expect(4.U)
      enqueue(dut, 0, 4)
      dut.clock.step()
      idle(dut)
      dut.io.debug.occupancy.expect(5.U)
    }
  }

  it should "match a seeded queue model over pointer wrap, out-of-order completion and simultaneous enqueue/commit" in {
    test(new AnsRob(params, 4)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      resetRob(dut)
      val random    = new scala.util.Random(0x524f42L)
      val queue     = scala.collection.mutable.ArrayBuffer.empty[Int]
      val issued    = scala.collection.mutable.Set.empty[Int]
      val completed = scala.collection.mutable.Set.empty[Int]
      var pending   = Seq.empty[Int]
      var allocated = 0
      var retired   = 0
      var cycle     = 0
      while ((allocated < 600 || queue.nonEmpty) && cycle < 1600) {
        idle(dut)
        completed ++= pending
        val commit = queue.takeWhile(completed).take(4).toSeq
        for (lane <- 0 until 4) {
          dut.io.commits.commitValid(lane).expect((lane < commit.size).B)
          if (lane < commit.size) dut.io.commits.info(lane).robIdx.expect((commit(lane) & 255).U)
        }
        dut.io.debug.occupancy.expect(queue.size.U)
        val demand = math.min(600 - allocated, random.nextInt(5))
        for (lane <- 0 until demand) dut.io.enq.needAlloc(lane).poke(true.B)
        val add    = if (dut.io.enq.canAcceptForDispatch.peek().litToBoolean) demand else 0
        for (lane <- 0 until add) enqueue(dut, lane, (allocated + lane) & 255)
        val wb     = random.shuffle(queue.filterNot(issued).toSeq).take(1 + random.nextInt(4))
        for ((idx, port) <- wb.zipWithIndex) complete(dut, port, idx & 255)
        pending = wb
        issued ++= wb
        queue.remove(0, commit.size)
        queue ++= allocated until allocated + add
        allocated += add
        retired += commit.size
        dut.clock.step()
        cycle += 1
      }
      retired shouldBe 600
      dut.io.debug.occupancy.expect(0.U)
      idle(dut)
      dut.clock.step(4)
      dut.io.debug.rabOccupancy.expect(0.U)
    }
  }
}
