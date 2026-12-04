package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._
import ansercore.backend.datapath._

/** Scalar ROB: ordered retirement and phased recovery of speculative rename state. */
class AnsRob(val params: BundleParams = BundleParams(), val writebackPorts: Int = 1) extends Module {
  private val config = AnsRobParams.from(params, writebackPorts)
  val io             = IO(new AnsRobIO(params, config))
  val enqPtr         = Module(new AnsRobEnqPtr(config))
  val banks          = Seq.tabulate(config.bankCount)(i => Module(new AnsRobBank(params, config, i)))
  val commit         = Module(new AnsRobCommit(params, config))
  val commitBuffer   = Module(new AnsRobCommitBuffer(params, config))
  val exceptionGen   = Module(new AnsRobExceptionGen(params, config))
  val boundary       = Module(new AnsRobBoundary(params))
  val rab            = Module(new AnsRobRab(params, config))

  // Keep eight-lane destination and architectural counts to three adder levels.
  private def sumCounts(values: Seq[UInt]): UInt = {
    if (values.size == 1) values.head
    else {
      val (left, right) = values.splitAt(values.size / 2)
      sumCounts(left) +& sumCounts(right)
    }
  }

  val pcMem             = Module(new AnsPcTargetMem(params, 5, config.robSize))
  for (i <- 0 until 4) { pcMem.io.read(i) <> io.pcRead(i) }
  for (i <- 0 until config.renameWidth) {
    pcMem.io.probe(i).valid          := io.enq.probe(i).valid
    pcMem.io.probe(i).bits.ftqPtr    := io.enq.probe(i).bits.ftqPtr
    pcMem.io.probe(i).bits.ftqOffset := 0.U
    pcMem.io.probe(i).bits.base      := io.enq.probe(i).bits.base
  }
  class Target extends Bundle {
    val valid      = Bool()
    val ready      = Bool()
    val robIdx     = UInt(params.robIndexWidth.W)
    val uop        = UInt(params.uop.uopIndexWidth.W)
    val completion = UInt(params.uop.completionIndexWidth.W)
    val pc         = UInt(params.pcWidth.W)
  }
  val targets           = RegInit(VecInit(Seq.fill(32)(0.U.asTypeOf(new Target))))
  val targetNeeds       = io.enq.probe.map(p => p.valid && p.bits.first && p.bits.needTarget)
  val targetCapacity    = PopCount(targets.map(t => !t.valid)) >= PopCount(targetNeeds)
  val resourcesReady    = pcMem.io.available && targetCapacity
  val allocationSlot    = Wire(Vec(config.renameWidth, UInt(5.W)))
  var freeSlots         = VecInit(targets.map(t => !t.valid)).asUInt
  for (lane <- 0 until config.renameWidth) {
    allocationSlot(lane) := PriorityEncoder(freeSlots)
    freeSlots = freeSlots & ~Mux(targetNeeds(lane), PriorityEncoderOH(freeSlots), 0.U(32.W))
  }
  val pcPendingBoundary = RegInit(false.B)

  val idle :: drain :: restore :: waitRestore :: walk :: settle :: Nil = Enum(6)
  val state                                                            = RegInit(idle)
  val flushPending                                                     = RegInit(false.B)
  val retainedTail                                                     = RegInit(0.U.asTypeOf(new AnsRobPtr(config)))
  val walkPtr                                                          = RegInit(0.U.asTypeOf(new AnsRobPtr(config)))
  val settleCount                                                      = RegInit(0.U(2.W))
  val snapshot                                                         = RegInit(0.U.asTypeOf(io.snapshotRestore))
  val recovering                                                       = state =/= idle || io.redirectIn.valid || flushPending
  io.recovering := recovering || boundary.io.hold
  io.restore    := state === restore && !io.redirectIn.valid

  when(boundary.io.flush.valid && io.flushAccepted)(flushPending := true.B)
  when(io.redirectIn.valid) {
    flushPending := false.B
    retainedTail := AnsRobPtr.fromUInt(io.redirectIn.bits.robIdx, config) +
      Mux(io.redirectIn.bits.flushItself, 0.U, 1.U)
    state        := drain
    settleCount  := 0.U
  }.otherwise {
    switch(state) {
      is(drain) {
        when(!rab.io.commitEnd)(settleCount := 0.U)
          .elsewhen(settleCount === 3.U)(state := restore)
          .otherwise(settleCount := settleCount + 1.U)
      }
      is(restore) {
        snapshot := io.snapshotRestore
        state    := waitRestore
      }
      is(waitRestore) {
        when(io.restoreDone) {
          walkPtr := Mux(snapshot.valid, snapshot.bits.robPtr, commit.io.deqPtr)
          state   := walk
        }
      }
      is(walk) {
        walkPtr := walkPtr + PopCount(io.commits.walkValid)
        when(rab.io.walkEnd) {
          state       := settle
          settleCount := 0.U
        }
      }
      is(settle) {
        when(settleCount =/= 3.U)(settleCount             := settleCount + 1.U)
        when(settleCount === 3.U && io.walkApplied)(state := idle)
      }
    }
  }

  enqPtr.io.needAlloc         := io.enq.needAlloc
  enqPtr.io.deqPtr            := commit.io.deqPtr
  enqPtr.io.deqCount          := commit.io.deqCount
  enqPtr.io.rewind.valid      := io.redirectIn.valid
  enqPtr.io.rewind.bits       := AnsRobPtr.fromUInt(io.redirectIn.bits.robIdx, config) +
    Mux(io.redirectIn.bits.flushItself, 0.U, 1.U)
  enqPtr.io.blocked           := !resourcesReady || recovering || pcPendingBoundary || boundary.io.hold || !rab.io.canAccept || banks
    .map(_.io.hasBlockBackward)
    .reduce(_ || _)
  io.enq.canAcceptForDispatch := enqPtr.io.canAcceptForDispatch
  io.enq.isEmpty              := enqPtr.io.isEmpty

  val accepted = io.enq.req.map(r => r.valid && io.enq.canAcceptForDispatch)
  val pointers = io.enq.req.map(r => AnsRobPtr.fromUInt(r.bits.robIdx, config))
  for (lane <- 0 until config.renameWidth) {
    val req = io.enq.req(lane).bits
    pcMem.io.acquire(lane).valid          := accepted(lane) && req.robUopIdx === 0.U
    pcMem.io.acquire(lane).bits.ftqPtr    := req.ftqPtr
    pcMem.io.acquire(lane).bits.ftqOffset := 0.U
    pcMem.io.acquire(lane).bits.base      := io.enq.probe(lane).bits.base
    when(accepted(lane)) {
      assert(io.enq.probe(lane).valid, "admission without resource probe")
      when(req.hasException || req.replayInst || req.commitSelfFlush || req.needTarget || req.isWfi) {
        assert(
          req.group.retireCount === 1.U,
          "precise event/control instruction must have a singleton architectural group",
        )
      }
    }
    when(accepted(lane) && targetNeeds(lane)) {
      val t = targets(allocationSlot(lane))
      t.valid := true.B; t.ready             := false.B; t.robIdx := req.robIdx
      t.uop   := req.robUopIdx; t.completion := 0.U
    }
  }
  val wb       = RegInit(0.U.asTypeOf(io.writeback))
  wb := io.writeback
  val liveWb = Wire(chiselTypeOf(wb))
  for (port <- 0 until config.writebackPorts) {
    val ptr      = AnsRobPtr.fromUInt(wb(port).bits.robIdx, config)
    val distance = (ptr.toUInt - commit.io.deqPtr.toUInt)(config.ptrWidth - 1, 0)
    val killed   = io.redirectIn.valid &&
      ptr.needFlush(AnsRobPtr.fromUInt(io.redirectIn.bits.robIdx, config), io.redirectIn.bits.flushItself)
    liveWb(port)       := wb(port)
    liveWb(port).valid := wb(port).valid && distance < enqPtr.io.occupancy && !killed
    when(
      io.redirectIn.valid &&
        AnsRobPtr
          .fromUInt(io.writeback(port).bits.robIdx, config)
          .needFlush(AnsRobPtr.fromUInt(io.redirectIn.bits.robIdx, config), io.redirectIn.bits.flushItself)
    ) {
      wb(port).valid := false.B
    }
  }

  val targetReadyNext = Wire(Vec(32, Bool()))
  for ((t, index) <- targets.zipWithIndex) {
    targetReadyNext(index) := t.ready
    val ptr     = AnsRobPtr.fromUInt(t.robIdx, config)
    val retired = t.valid && (t.robIdx - commit.io.deqPtr.toUInt)(config.ptrWidth - 1, 0) < commit.io.deqCount
    val killed  = io.redirectIn.valid && ptr.needFlush(
      AnsRobPtr.fromUInt(io.redirectIn.bits.robIdx, config),
      io.redirectIn.bits.flushItself,
    )
    when(t.valid && (retired || killed))(t.valid := false.B)
    for (w <- liveWb) {
      when(
        w.valid && t.valid && w.bits.robIdx === t.robIdx && w.bits.robUopIdx === t.uop && w.bits.completionIdx === t.completion &&
          w.bits.resolvedNextPc.valid
      ) {
        targetReadyNext(index) := true.B
        t.ready                := true.B
        t.pc                   := w.bits.resolvedNextPc.bits
      }
    }
  }
  io.snapshotCapture := 0.U.asTypeOf(io.snapshotCapture)
  for (lane <- 0 until config.renameWidth) {
    val req = io.enq.req(lane).bits
    enqPtr.io.enq(lane).valid := accepted(lane)
    enqPtr.io.enq(lane).bits  := pointers(lane)
    rab.io.enq(lane).valid    := accepted(lane)
    rab.io.enq(lane).bits     := req
    val candidate = exceptionGen.io.enq(lane)
    candidate                    := 0.U.asTypeOf(candidate)
    candidate.valid              := accepted(lane) && (req.hasException || req.replayInst || req.commitSelfFlush)
    candidate.bits.robIdx        := req.robIdx
    candidate.bits.robUopIdx     := req.robUopIdx
    candidate.bits.exceptionBits := req.exceptionBits
    candidate.bits.trapValue     := req.trapValue
    candidate.bits.replayInst    := req.replayInst
    candidate.bits.flushPipe     := req.commitSelfFlush
    when(accepted(lane) && req.snapshotFirst) {
      io.snapshotCapture.valid       := true.B
      io.snapshotCapture.bits.slot   := req.snapshotSlot
      io.snapshotCapture.bits.robPtr := AnsRobPtr.fromUInt(req.robIdx, config)
      io.snapshotCapture.bits.rabPtr := rab.io.enqPtr +
        PopCount((0 until lane).map(i => accepted(i) && io.enq.req(i).bits.needWriteRf))
    }
  }

  val walkRemaining = (retainedTail.toUInt - walkPtr.toUInt)(config.ptrWidth - 1, 0)
  val walkCount     = Mux(walkRemaining > config.walkWidth.U, config.walkWidth.U, walkRemaining)
  commitBuffer.io.head       := commit.io.deqPtr
  commitBuffer.io.recovering := recovering
  commitBuffer.io.retired    := commit.io.retiredSlots
  commitBuffer.io.seek.valid := !io.redirectIn.valid && ((state === waitRestore && io.restoreDone) || state === walk)
  commitBuffer.io.seek.bits  := Mux(
    state === waitRestore,
    Mux(snapshot.valid, snapshot.bits.robPtr, commit.io.deqPtr),
    walkPtr + walkCount,
  )
  val walkPtrs = (0 until config.walkWidth).map(i => walkPtr + i.U)
  for ((bank, bankIndex) <- banks.zipWithIndex) {
    for (row <- 0 until config.bankEntries) {
      pcMem.io.release(row * config.bankCount + bankIndex) := bank.io.release(row)
    }
    bank.io.head      := commit.io.deqPtr
    bank.io.occupancy := enqPtr.io.occupancy
    bank.io.readRowOH := commitBuffer.io.readRowOH
    bank.io.writeback := liveWb
    bank.io.redirect  := io.redirectIn
    for (row <- 0 until config.bankEntries) {
      bank.io.clear(row) := commit.io.retiredSlots(bankIndex) && commit.io.deqPtr.row === row.U
    }

    val hits         = accepted.zip(pointers).map { case (fire, ptr) => fire && ptr.bank === bankIndex.U }
    val requests     = hits.zip(io.enq.req.map(_.bits))
    val first        = PriorityMux(requests)
    val last         = PriorityMux(requests.reverse)
    val previous     = bank.io.updateData
    val continuing   = previous.valid && previous.robIdx === first.robIdx
    val oldUops      = Mux(continuing, previous.enqueuedUops, 0.U)
    val acceptedUops = oldUops +& PopCount(hits)
    val destCount    = Mux(continuing, previous.realDestSize, 0.U) +&
      PopCount(requests.map { case (hit, req) => hit && req.needWriteRf })
    bank.io.writeAddr := AnsRobPtr.fromUInt(first.robIdx, config).row
    bank.io.writeData.valid := hits.reduce(_ || _)
    val entry = bank.io.writeData.bits
    entry.elements.foreach { case (name, data) =>
      data := Mux(continuing, previous.elements(name), 0.U.asTypeOf(data))
    }
    entry.valid := true.B
    entry.allocFlag     := Mux(continuing, previous.allocFlag, AnsRobPtr.fromUInt(first.robIdx, config).flag)
    entry.lastIsRvc     := last.lastIsRvc
    when(!continuing) {
      entry.targetSlot.valid := Mux1H(hits, targetNeeds)
      entry.targetSlot.bits  := PriorityMux(hits.zip(allocationSlot))
    }
    entry.ftqPtr        := last.ftqPtr
    entry.ftqOffset     := last.lastOffset
    entry.commitType    := first.commitType
    entry.group         := Mux(continuing, previous.group, first.group)
    entry.enqueuedUops  := acceptedUops
    entry.pendingWB     := Mux(continuing, previous.pendingWB, first.group.numWB)
    entry.realDestSize  := destCount
    entry.needFlush     := (continuing && previous.needFlush) || requests
      .map { case (hit, req) =>
        hit && (req.hasException || req.replayInst || req.commitSelfFlush)
      }
      .reduce(_ || _)
    entry.fpWen         := (continuing && previous.fpWen) || requests.map { case (hit, req) => hit && req.fpWen }.reduce(_ || _)
    entry.flushPipe     := (continuing && previous.flushPipe) ||
      requests.map { case (hit, req) => hit && req.commitSelfFlush }.reduce(_ || _)
    entry.blockBackward := (continuing && previous.blockBackward) ||
      requests.map { case (hit, req) => hit && req.blockBackward }.reduce(_ || _)
    entry.isWfi         := first.isWfi
    when(bank.io.writeData.valid) {
      assert(
        first.group.numUops =/= 0.U && first.group.numUops <= params.uop.maxUopsPerEntry.U,
        "invalid ROB group size",
      )
      assert(first.group.numWB <= params.uop.maxWbPerEntry.U, "ROB completion capacity exceeded")
      assert(
        first.group.retireCount =/= 0.U && first.group.retireCount <= params.uop.maxArchInstrsPerEntry.U,
        "invalid ROB architecture count",
      )
      assert(acceptedUops <= first.group.numUops, "too many ROB group members")
      assert(destCount <= params.uop.maxArchDestsPerEntry.U, "ROB destination capacity exceeded")
      when(previous.valid) {
        assert(continuing, "ROB allocation overwrote a live entry with a different generation")
      }
      when(continuing) {
        assert(
          previous.allocFlag === AnsRobPtr.fromUInt(first.robIdx, config).flag,
          "continued ROB group changed generation",
        )
        assert(previous.group.asUInt === first.group.asUInt, "continued ROB group description mismatch")
        assert(previous.ftqPtr === first.ftqPtr, "continued ROB group crossed FTQ entries")
        when(first.group.retireCount === 1.U) {
          assert(
            previous.ftqOffset === first.lastOffset && previous.lastIsRvc === first.lastIsRvc,
            "micro-operations changed architectural PC",
          )
        }
      }
      for (((hit, req), lane) <- requests.zipWithIndex) {
        when(hit) {
          assert(req.ftqPtr === first.ftqPtr, "ROB group crossed FTQ entries")
          when(first.group.retireCount === 1.U) {
            assert(
              req.lastOffset === first.lastOffset && req.lastIsRvc === first.lastIsRvc,
              "micro-operations changed architectural PC",
            )
          }
          assert(req.robIdx === first.robIdx, "different ROB entries collided in a bank")
          assert(req.group.asUInt === first.group.asUInt, "ROB group description mismatch")
          assert(req.robUopIdx === oldUops +& PopCount(hits.take(lane)), "non-contiguous ROB member admission")
        }
      }
    }
  }

  val currentLine = VecInit(banks.map(_.io.readData))
  val nextLine    = VecInit(banks.map(_.io.nextReadData))
  commitBuffer.io.current    := currentLine
  commitBuffer.io.next       := nextLine
  for (bank <- 0 until config.bankCount) {
    def targetIsReady(entry: AnsRobEntryView): Bool = {
      val slot = entry.targetSlot.bits
      targets(slot).valid && targets(slot).robIdx === entry.robIdx && targetReadyNext(slot)
    }
    commitBuffer.io.currentTargetReady(bank) := targetIsReady(currentLine(bank))
    commitBuffer.io.nextTargetReady(bank) := targetIsReady(nextLine(bank))
  }
  commit.io.candidates       := commitBuffer.io.entries
  commit.io.lineTag          := commitBuffer.io.lineTag
  commit.io.lineValid        := commitBuffer.io.valid
  commit.io.consumed         := commitBuffer.io.consumed
  commit.io.target           := targets(commit.io.targetSlot).pc
  commit.io.blocked          := recovering || boundary.io.busy || pcPendingBoundary
  commit.io.nonSpecBusy      := io.nonSpecBusy
  commit.io.mmioBusy         := io.lsq.mmioBusy
  commit.io.interruptPending := io.csr.interrupt.valid
  commit.io.wfiEvent         := io.csr.wfiEvent
  commit.io.criticalError    := io.csr.criticalErrorState
  commit.io.oldestException  := exceptionGen.io.out
  // Walk may span two rows; reuse the same parallel reads without widening the retirement cache.
  val walkBanks   = VecInit((0 until config.bankCount).map(i => Mux(i.U < walkPtr.bank, nextLine(i), currentLine(i))))
  val walkEntries = VecInit(walkPtrs.map(ptr => walkBanks(ptr.bank)))
  val liveHead    = currentLine(commit.io.deqPtr.bank)
  pcMem.io.read(4).valid     := commit.io.pcQuery.valid
  pcMem.io.read(4).ftqPtr    := commit.io.pcQuery.bits.ftqPtr
  pcMem.io.read(4).ftqOffset := commit.io.pcQuery.bits.ftqOffset
  val pcSequential = RegEnable(commit.io.pcSequential, commit.io.pcQuery.valid)
  val pcIsRvc      = RegEnable(commit.io.pcIsRvc, commit.io.pcQuery.valid)
  val pcOverride   = RegEnable(commit.io.pcOverride, commit.io.pcQuery.valid)
  val pcResponse   = RegNext(commit.io.pcQuery.valid, false.B)
  val resolvedPc   =
    Mux(pcOverride.valid, pcOverride.bits, pcMem.io.read(4).pc + Mux(pcSequential, Mux(pcIsRvc, 2.U, 4.U), 0.U))
  pcPendingBoundary := commit.io.boundary.valid
  val pendingContext = RegEnable(commit.io.boundary.bits, commit.io.boundary.valid)
  val archNextPc     = RegInit(0.U.asTypeOf(Valid(UInt(params.pcWidth.W))))
  when(io.bootPc.valid && !archNextPc.valid)(archNextPc := io.bootPc)
  when(pcResponse && pcSequential) {
    archNextPc.valid := true.B
    archNextPc.bits  := resolvedPc
  }
  when(boundary.io.flush.valid && io.flushAccepted) {
    archNextPc.valid := true.B
    archNextPc.bits  := boundary.io.flush.bits.target
  }
  val emptyInterrupt = enqPtr.io.isEmpty && archNextPc.valid && io.csr.interrupt.valid &&
    !recovering && !boundary.io.busy && !pcPendingBoundary && !pcResponse && !io.csr.criticalErrorState
  boundary.io.capture.valid := pcPendingBoundary
  boundary.io.capture.bits := pendingContext
  boundary.io.capture.bits.pc := resolvedPc
  when(emptyInterrupt) {
    boundary.io.capture          := 0.U.asTypeOf(boundary.io.capture)
    boundary.io.capture.valid    := true.B
    boundary.io.capture.bits.cut := commit.io.deqPtr.toUInt
    boundary.io.capture.bits.pc  := archNextPc.bits
  }
  boundary.io.interrupt := io.csr.interrupt
  io.csr.trap <> boundary.io.trap
  boundary.io.target <> io.csr.target
  boundary.io.flushAccepted := io.flushAccepted
  io.precisePending := boundary.io.hold || commit.io.boundary.valid || pcPendingBoundary
  io.nonSpecHead.valid := liveHead.valid && liveHead.robIdx === commit.io.deqPtr.toUInt && liveHead.allEnqueued &&
    (!liveHead.needFlush || (exceptionGen.io.out.valid &&
      exceptionGen.io.out.bits.robIdx === commit.io.deqPtr.toUInt &&
      !exceptionGen.io.out.bits.exceptionBits.orR && !exceptionGen.io.out.bits.replayInst)) && !recovering && !boundary.io.hold && !pcPendingBoundary
  io.nonSpecHead.bits := commit.io.deqPtr.toUInt
  exceptionGen.io.redirect := io.redirectIn
  exceptionGen.io.writeback := liveWb
  exceptionGen.io.retireBase := commit.io.deqPtr.toUInt
  exceptionGen.io.retireCount := commit.io.deqCount

  io.commits             := commit.io.commits
  io.commits.isWalk      := state === walk && !io.redirectIn.valid
  for (lane <- 0 until config.walkWidth) {
    io.commits.walkValid(lane)             := io.commits.isWalk && lane.U < walkRemaining
    io.commits.walkInfo(lane).realDestSize := walkEntries(lane).realDestSize
    when(io.commits.walkValid(lane)) {
      assert(
        walkEntries(lane).valid && walkEntries(lane).robIdx === walkPtrs(lane).toUInt,
        "Walk crossed a missing ROB entry",
      )
    }
  }
  rab.io.demand          := PopCount(io.enq.needAlloc)
  rab.io.commitSize      := sumCounts(
    io.commits.info
      .zip(io.commits.commitValid)
      .map { case (info, valid) => Mux(valid, info.realDestSize, 0.U) }
  )
  rab.io.recovering      := recovering
  rab.io.redirect        := io.redirectIn.valid
  rab.io.startWalk.valid := state === waitRestore && io.restoreDone && !io.redirectIn.valid
  rab.io.startWalk.bits  := Mux(snapshot.valid, snapshot.bits.rabPtr, rab.io.deqPtr)
  rab.io.walkSize        := sumCounts(
    io.commits.walkInfo
      .zip(io.commits.walkValid)
      .map { case (info, valid) => Mux(valid, info.realDestSize, 0.U) }
  )
  rab.io.walkLast        := state === walk && walkRemaining <= config.walkWidth.U
  rab.io.finish          := state === walk && rab.io.walkEnd && !io.redirectIn.valid

  io.rabCommits         := rab.io.rabCommits
  io.robDeqPtr          := commit.io.deqPtr
  io.flushOut           := boundary.io.flush
  io.lsq.lcommit        := PopCount(io.commits.info.zip(io.commits.commitValid).map { case (entry, valid) =>
    valid && (entry.commitType === CommitType.load.U || entry.commitType === CommitType.atomic.U)
  })
  io.lsq.scommit        := PopCount(io.commits.info.zip(io.commits.commitValid).map { case (entry, valid) =>
    valid && (entry.commitType === CommitType.store.U || entry.commitType === CommitType.atomic.U)
  })
  io.lsq.deqCount       := commit.io.deqCount
  io.lsq.pendingPtr     := commit.io.deqPtr
  io.csr.fflags.valid   := io.commits.info.zip(io.commits.commitValid).map { case (e, v) => v && e.wflags }.reduce(_ || _)
  io.csr.fflags.bits    := io.commits.info
    .zip(io.commits.commitValid)
    .map { case (e, v) => Mux(v && e.wflags, e.fflags, 0.U) }
    .reduce(_ | _)
  io.csr.dirtyFs        := io.commits.info.zip(io.commits.commitValid).map { case (e, v) => v && e.fpWen }.reduce(_ || _)
  io.csr.retiredInstr   := sumCounts(
    io.commits.info
      .zip(io.commits.commitValid)
      .map { case (e, v) => Mux(v, e.retireCount, 0.U) }
  )
  io.debug.occupancy    := enqPtr.io.occupancy
  io.debug.enqPtr       := enqPtr.io.enqPtr
  io.debug.head         := liveHead
  io.debug.rabOccupancy := rab.io.occupancy
  io.debug.rabPending   := rab.io.pending
  io.debug.recovering   := recovering || boundary.io.hold
}
