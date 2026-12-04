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
    case b: Record => b.elements.values.foreach(zero)
    case other     => fail(s"unsupported test input: $other")
  }

  private def idle(dut: AnsRob): Unit = {
    zero(dut.io.enq.probe)
    dut.io.pcRead.foreach { r => zero(r.valid); zero(r.ftqPtr); zero(r.ftqOffset) }
    zero(dut.io.enq.needAlloc)
    zero(dut.io.enq.req)
    zero(dut.io.snapshotRestore)
    dut.io.restoreDone.poke(false.B)
    dut.io.walkApplied.poke(true.B)
    zero(dut.io.redirectIn)
    zero(dut.io.writeback)
    dut.io.lsq.mmioBusy.poke(false.B)
    zero(dut.io.csr.interrupt); zero(dut.io.csr.target.bits); dut.io.csr.target.valid.poke(false.B)
    dut.io.csr.trap.ready.poke(true.B); zero(dut.io.bootPc)
    dut.io.nonSpecBusy.poke(false.B); dut.io.flushAccepted.poke(true.B)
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
    dut.io.enq.probe(lane).valid.poke(true.B)
    dut.io.enq.probe(lane).bits.base.poke(0x1000.U)
    dut.io.enq.probe(lane).bits.first.poke(true.B)
    req.bits.lastIsRvc.poke(false.B)
    req.bits.group.retireCount.poke(size.U)
    req.bits.group.numWB.poke(size.U)
    req.bits.robUopIdx.poke(0.U)
    req.bits.logicalDest.poke((lane + 1).U)
    req.bits.pdest.poke((index % 64 + lane + 1).U)
    req.bits.lastOffset.poke((2 * lane).U)
    req.bits.group.numUops.poke(size.U)
    req.bits.intWen.poke(true.B)
  }

  private def expectNoRetirement(dut: AnsRob): Unit = {
    dut.io.commits.commitValid.foreach(_.expect(false.B))
    dut.io.commits.walkValid.foreach(_.expect(false.B))
    dut.io.rabCommits.commitValid.foreach(_.expect(false.B))
    dut.io.rabCommits.walkValid.foreach(_.expect(false.B))
    dut.io.flushOut.valid.expect(false.B)
    dut.io.csr.trap.valid.expect(false.B)
    dut.io.csr.fflags.valid.expect(false.B)
    dut.io.csr.retiredInstr.expect(0.U)
    dut.io.lsq.deqCount.expect(0.U)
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
      zero(dut.io.head); dut.io.occupancy.poke(128.U)
      zero(dut.io.writeData)
      dut.io.writeAddr.poke(0.U)
      dut.io.readRowOH.poke(1.U)
      dut.reset.poke(true.B)
      dut.clock.step()
      dut.reset.poke(false.B)
      dut.io.readData.valid.expect(false.B)
      for (row <- Seq(0, 7, 15)) {
        dut.io.writeAddr.poke(row.U)
        dut.io.writeData.valid.poke(true.B)
        dut.io.writeData.bits.valid.poke(true.B)
        dut.io.writeData.bits.ftqOffset.poke((row % 8).U)
        dut.clock.step()
      }
      dut.io.writeData.valid.poke(false.B)
      for (row <- Seq(0, 7, 15)) {
        dut.io.readRowOH.poke((BigInt(1) << row).U)
        dut.io.readData.valid.expect(true.B)
        dut.io.readData.ftqOffset.expect((row % 8).U)
      }
      dut.io.clear(15).poke(true.B)
      dut.clock.step()
      dut.io.readData.valid.expect(false.B)
      dut.io.writeAddr.poke(15.U)
      dut.io.writeData.valid.poke(true.B)
      dut.io.writeData.bits.ftqOffset.poke(3.U)
      dut.clock.step()
      dut.io.readData.valid.expect(true.B)
      dut.io.updateData.ftqOffset.expect(3.U)
      dut.io.readRowOH.poke(128.U)
      dut.io.readData.valid.expect(true.B)
    }
  }

  private def complete(dut: AnsRob, port: Int, index: Int, member: Int = 0, data: Boolean = false): Unit = {
    val wb = dut.io.writeback(port)
    wb.valid.poke(true.B)
    wb.bits.robIdx.poke(index.U)
    wb.bits.robUopIdx.poke(member.U)
    wb.bits.completionIdx.poke((if (data) 1 else 0).U)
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
      dut.io.commits.commitValid.foreach(_.expect(false.B)); dut.clock.step() // capture completed row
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
      for (lane <- 0 until 2) {
        dut.io.enq.req(lane).bits.group.retireCount.poke(4.U)
        dut.io.enq.req(lane).bits.group.numWB.poke(2.U)
      }
      dut.clock.step()
      idle(dut)
      complete(dut, 0, 0)
      dut.clock.step()
      idle(dut)
      dut.io.commits.commitValid.foreach(_.expect(false.B))
      enqueue(dut, 0, 0, 3)
      dut.io.enq.req(0).bits.robUopIdx.poke(2.U)
      dut.io.enq.req(0).bits.lastOffset.poke(6.U)
      dut.io.enq.req(0).bits.group.retireCount.poke(4.U)
      dut.io.enq.req(0).bits.group.numWB.poke(2.U)
      dut.clock.step()
      idle(dut)
      dut.io.debug.head.enqueuedUops.expect(3.U)
      dut.io.debug.head.group.numWB.expect(2.U)
      dut.io.debug.head.pendingWB.expect(1.U)
      complete(dut, 0, 0, 2)
      dut.io.writeback(0).bits.writeFflags.poke(true.B)
      dut.io.writeback(0).bits.fflags.poke(5.U)
      dut.clock.step()
      idle(dut)
      dut.io.commits.commitValid(0).expect(false.B); dut.clock.step() // capture completed row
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
      dut.io.enq.req(0).bits.group.numWB.poke(2.U)
      dut.io.enq.req(0).bits.commitType.poke(CommitType.store.U)
      dut.io.enq.req(0).bits.intWen.poke(false.B)
      dut.io.enq.req(1).bits.commitType.poke(CommitType.atomic.U)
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
      dut.io.commits.commitValid.foreach(_.expect(false.B)); dut.clock.step()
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
      dut.io.enq.req(1).bits.group.numWB.poke(2.U)
      dut.clock.step()
      idle(dut)
      complete(dut, 0, 1)
      dut.io.writeback(0).bits.exceptionBits.poke(128.U)
      dut.io.writeback(0).bits.faultFinal.poke(true.B)
      dut.io.writeback(0).bits.trapValue.poke(0xdead.U)
      dut.clock.step()
      idle(dut)
      dut.io.flushOut.valid.expect(false.B)
      complete(dut, 0, 0)
      dut.clock.step()
      idle(dut)
      dut.io.commits.commitValid(0).expect(false.B); dut.clock.step() // capture completed row
      dut.io.commits.commitValid(0).expect(true.B)
      dut.io.commits.commitValid(1).expect(false.B)
      dut.clock.step()
      dut.clock.step(2)                                               // synchronous PC response, then boundary capture
      dut.io.csr.trap.valid.expect(true.B)
      dut.io.csr.trap.bits.trapValue.expect(0xdead.U)
      dut.io.csr.trap.valid.expect(true.B)
      dut.clock.step()                                                // accept trap
      dut.io.csr.target.valid.poke(true.B); dut.io.csr.target.bits.cut.poke(1.U)
      dut.io.csr.target.bits.target.poke(0x8000.U)
      dut.io.flushOut.valid.expect(true.B); dut.io.flushOut.bits.target.expect(0x8000.U)
      dut.clock.step(); dut.io.csr.target.valid.poke(false.B)
      recover(dut, 1, itself = true) shouldBe empty
      dut.io.debug.occupancy.expect(0.U)

      enqueue(dut, 0, 1)
      dut.clock.step()
      idle(dut)
      complete(dut, 0, 1)
      dut.io.writeback(0).bits.replayInst.poke(true.B)
      dut.clock.step()
      idle(dut)
      dut.io.csr.trap.valid.expect(false.B)
      dut.clock.step(3) // row capture, PC response, then replay boundary capture
      dut.io.flushOut.valid.expect(true.B)
      dut.io.flushOut.bits.target.expect(0x1000.U)
      dut.io.commits.commitValid(0).expect(false.B)
      dut.clock.step()  // redirect accepted
      recover(dut, 1, itself = true)

      enqueue(dut, 0, 1)
      dut.io.enq.req(0).bits.lastIsRvc.poke(true.B)
      dut.clock.step()
      idle(dut)
      complete(dut, 0, 1)
      dut.io.writeback(0).bits.flushPipe.poke(true.B)
      dut.clock.step()
      idle(dut)
      dut.io.commits.commitValid(0).expect(false.B); dut.clock.step() // capture completed row
      dut.io.commits.commitValid(0).expect(true.B)
      dut.clock.step(2)
      dut.io.flushOut.valid.expect(true.B)
      dut.io.flushOut.bits.target.expect(0x1002.U)
      dut.io.flushOut.bits.flushItself.expect(true.B)
      dut.io.flushOut.bits.robIdx.expect(2.U)
      dut.clock.step()
      recover(dut, 2, itself = true)
      dut.io.debug.occupancy.expect(0.U)
    }
  }

  it should "honor interrupt, MMIO, WFI and critical-error boundaries" in {
    test(new AnsRob(params)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      resetRob(dut)
      enqueue(dut, 0, 0)
      dut.clock.step()
      idle(dut)
      dut.io.csr.interrupt.valid.poke(true.B)
      dut.io.csr.interrupt.bits.cause.poke(7.U); dut.io.csr.interrupt.bits.targetPrivilege.poke(3.U)
      dut.io.csr.trap.valid.expect(false.B) // unfinished head cannot be interrupted
      complete(dut, 0, 0); dut.clock.step(); zero(dut.io.writeback); dut.clock.step()
      dut.io.commits.commitValid(0).expect(true.B)
      dut.clock.step(2)
      dut.io.csr.trap.valid.expect(true.B); dut.io.csr.trap.bits.pc.expect(0x1004.U)
      dut.io.csr.trap.bits.isInterrupt.expect(true.B)
      dut.clock.step()
      dut.io.csr.target.valid.poke(true.B); dut.io.csr.target.bits.cut.poke(1.U)
      dut.io.csr.target.bits.target.poke(0x9000.U)
      dut.io.flushOut.bits.target.expect(0x9000.U)
      dut.clock.step(); idle(dut)
      recover(dut, 1, itself = true)
      enqueue(dut, 0, 1)
      dut.io.enq.req(0).bits.isWfi.poke(true.B)
      dut.clock.step()
      idle(dut)
      complete(dut, 0, 1)
      dut.clock.step()
      idle(dut)
      dut.io.commits.commitValid(0).expect(false.B)
      dut.clock.step() // capture the WFI completion before checking wakeup
      dut.io.csr.wfiEvent.poke(true.B)
      dut.io.commits.commitValid(0).expect(true.B)
      dut.clock.step()
      idle(dut)
      enqueue(dut, 0, 2)
      dut.clock.step()
      idle(dut)
      complete(dut, 0, 2)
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
      val random       = new scala.util.Random(0x524f42L)
      val queue        = scala.collection.mutable.ArrayBuffer.empty[Int]
      val issued       = scala.collection.mutable.Set.empty[Int]
      val completed    = scala.collection.mutable.Set.empty[Int]
      var pending      = Seq.empty[Int]
      var registeredWb = Seq.empty[Int]
      var allocated    = 0
      var retired      = 0
      var cycle        = 0
      while ((allocated < 600 || queue.nonEmpty) && cycle < 1600) {
        idle(dut)
        completed ++= pending
        val commit = queue.takeWhile(completed).take(math.min(4, 8 - (retired & 7))).toSeq
        for (lane <- 0 until 4) {
          dut.io.commits.commitValid(lane).expect((lane < commit.size).B)
          if (lane < commit.size) dut.io.commits.base.expect((commit.head & 255).U)
        }
        dut.io.debug.occupancy.expect(queue.size.U)
        val demand = math.min(600 - allocated, random.nextInt(5))
        for (lane <- 0 until demand) dut.io.enq.needAlloc(lane).poke(true.B)
        val add    = if (dut.io.enq.canAcceptForDispatch.peek().litToBoolean) demand else 0
        for (lane <- 0 until add) enqueue(dut, lane, (allocated + lane) & 255)
        val wb     = random.shuffle(queue.filterNot(issued).toSeq).take(1 + random.nextInt(4))
        for ((idx, port) <- wb.zipWithIndex) complete(dut, port, idx & 255)
        pending = registeredWb
        registeredWb = wb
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
  it should "accept interrupts after every scalar class and use resolved control-flow successors" in {
    test(new AnsRob(params, 2)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      for (fu <- Seq(FuType.alu, FuType.ldu, FuType.stu, FuType.mou, FuType.csr, FuType.fence, FuType.jmp)) {
        resetRob(d)
        enqueue(d, 0, 0)
        d.io.enq.req(0).bits.group.numWB.poke((if (fu == FuType.stu) 2 else 1).U)
        d.io.enq.probe(0).bits.needTarget.poke((fu == FuType.jmp).B)
        d.io.enq.req(0).bits.needTarget.poke((fu == FuType.jmp).B)
        d.io.enq.req(0).bits.blockBackward.poke(true.B)
        d.clock.step(); idle(d)
        d.io.csr.interrupt.valid.poke(true.B); d.io.csr.interrupt.bits.cause.poke(7.U)
        d.io.csr.interrupt.bits.targetPrivilege.poke(3.U)
        d.io.csr.trap.valid.expect(false.B)
        complete(d, 0, 0)
        if (fu == FuType.stu) complete(d, 1, 0, data = true)
        if (fu == FuType.jmp) {
          d.io.writeback(0).bits.nextValid.get.poke(true.B)
          d.io.writeback(0).bits.value.get.poke(0x7002.U)
        }
        d.clock.step(); zero(d.io.writeback)
        d.io.commits.commitValid(0).expect(false.B)
        d.clock.step() // row cache and target table capture the same registered completion
        d.io.commits.commitValid(0).expect(true.B)
        d.io.csr.trap.valid.expect(false.B)
        d.io.precisePending.expect(true.B)
        d.clock.step(2)
        d.io.csr.trap.valid.expect(true.B)
        d.io.csr.trap.bits.pc.expect((if (fu == FuType.jmp) 0x7002 else 0x1004).U)
        d.io.csr.trap.bits.cut.expect(1.U)
        d.io.commits.commitValid.foreach(_.expect(false.B))
      }
    }
  }
  it should "take empty ROB interrupts only with an initialized architectural PC" in {
    test(new AnsRob(params)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      resetRob(d)
      d.io.csr.interrupt.valid.poke(true.B); d.io.csr.interrupt.bits.cause.poke(11.U)
      d.io.csr.interrupt.bits.targetPrivilege.poke(3.U)
      d.clock.step(3); d.io.csr.trap.valid.expect(false.B)
      d.io.bootPc.valid.poke(true.B); d.io.bootPc.bits.poke(0x2340.U)
      d.clock.step(); d.io.bootPc.valid.poke(false.B)
      d.io.precisePending.expect(true.B); d.clock.step()
      d.io.csr.trap.valid.expect(true.B); d.io.csr.trap.bits.pc.expect(0x2340.U)
      d.clock.step()
      d.io.csr.target.valid.poke(true.B); d.io.csr.target.bits.cut.poke(0.U)
      d.io.csr.target.bits.target.poke(0x8000.U)
      d.io.flushOut.valid.expect(true.B); d.io.flushOut.bits.ftqValid.expect(false.B)
    }
  }

  it should "backpressure a full target table and reuse capacity after a resolved branch retires" in {
    test(new AnsRob(params, 2)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      resetRob(d)
      for (base <- 0 until 32 by 4) {
        idle(d)
        for (lane <- 0 until 4) {
          enqueue(d, lane, base + lane)
          d.io.enq.probe(lane).bits.needTarget.poke(true.B)
          d.io.enq.req(lane).bits.needTarget.poke(true.B)
        }
        d.io.enq.canAcceptForDispatch.expect(true.B)
        d.clock.step()
      }
      idle(d)
      d.io.enq.probe(0).valid.poke(true.B)
      d.io.enq.probe(0).bits.first.poke(true.B)
      d.io.enq.probe(0).bits.needTarget.poke(true.B)
      d.io.enq.probe(0).bits.base.poke(0x1000.U)
      d.io.enq.canAcceptForDispatch.expect(false.B)
      // A younger target cannot release the head, even when its target is ready.
      complete(d, 0, 1)
      d.io.writeback(0).bits.nextValid.get.poke(true.B)
      d.io.writeback(0).bits.value.get.poke(0x3000.U)
      d.clock.step(); zero(d.io.writeback); d.clock.step()
      d.io.commits.commitValid.foreach(_.expect(false.B))
      d.io.enq.canAcceptForDispatch.expect(false.B)
      complete(d, 0, 0)
      d.io.writeback(0).bits.nextValid.get.poke(true.B)
      d.io.writeback(0).bits.value.get.poke(0x2000.U)
      d.clock.step(); zero(d.io.writeback)
      d.io.commits.commitValid(0).expect(false.B)   // completion updates the table next edge
      d.clock.step(); d.io.commits.commitValid(0).expect(true.B)
      d.io.enq.canAcceptForDispatch.expect(false.B) // no same-cycle free bypass
      d.clock.step(); d.io.enq.canAcceptForDispatch.expect(true.B)
      d.io.debug.occupancy.expect(30.U)
    }
  }

}
