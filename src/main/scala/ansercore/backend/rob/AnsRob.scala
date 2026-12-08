package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._
import ansercore.backend.datapath._

/** Scalar ROB: ordered retirement and phased recovery of speculative rename state. */
class AnsRob(
  val params:            BundleParams             = BundleParams(),
  val writebackPorts:    Int                      = 1,
  val writebackTopology: Option[AnsRobWbTopology] = None,
) extends Module {
  private val config = AnsRobParams.from(params, writebackPorts, writebackTopology)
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

  val boundaryPcPending = RegInit(false.B)

  // Apply already committed mappings, restore rename state, replay surviving mappings, then
  // wait for those writes to take effect. Keep the phase order and existing pipeline waits.
  val idle :: waitCommittedMappings :: requestRenameRestore :: waitRenameRestore :: replaySurvivingMappings :: waitReplayApplied :: Nil =
    Enum(6)

  val recoveryState            = RegInit(idle)
  val redirectBroadcastPending = RegInit(false.B)
  val retainedTail             = RegInit(0.U.asTypeOf(new AnsRobPtr(config)))
  val walkPtr                  = RegInit(0.U.asTypeOf(new AnsRobPtr(config)))
  val recoveryWaitCycles       = RegInit(0.U(2.W))
  val snapshot                 = RegInit(0.U.asTypeOf(io.snapshotRestore))
  val recovering               = recoveryState =/= idle || io.redirectIn.valid || redirectBroadcastPending
  io.recovering := recovering || boundary.io.boundaryProtectionActive
  io.restore    := recoveryState === requestRenameRestore && !io.redirectIn.valid

  when(boundary.io.flush.valid && io.flushAccepted)(redirectBroadcastPending := true.B)
  when(io.redirectIn.valid) {
    redirectBroadcastPending := false.B
    retainedTail             := AnsRobPtr.fromUInt(io.redirectIn.bits.robIdx, config) +
      Mux(io.redirectIn.bits.flushItself, 0.U, 1.U)
    recoveryState            := waitCommittedMappings
    recoveryWaitCycles       := 0.U
  }.otherwise {
    switch(recoveryState) {
      is(waitCommittedMappings) {
        when(!rab.io.commitEnd)(recoveryWaitCycles := 0.U)
          .elsewhen(recoveryWaitCycles === 3.U)(recoveryState := requestRenameRestore)
          .otherwise(recoveryWaitCycles := recoveryWaitCycles + 1.U)
      }
      is(requestRenameRestore) {
        snapshot      := io.snapshotRestore
        recoveryState := waitRenameRestore
      }
      is(waitRenameRestore) {
        when(io.restoreDone) {
          walkPtr       := Mux(snapshot.valid, snapshot.bits.robPtr, commit.io.deqPtr)
          recoveryState := replaySurvivingMappings
        }
      }
      is(replaySurvivingMappings) {
        walkPtr := walkPtr + PopCount(io.commits.walkValid)
        when(rab.io.walkEnd) {
          recoveryState      := waitReplayApplied
          recoveryWaitCycles := 0.U
        }
      }
      is(waitReplayApplied) {
        when(recoveryWaitCycles =/= 3.U)(recoveryWaitCycles              := recoveryWaitCycles + 1.U)
        when(recoveryWaitCycles === 3.U && io.walkApplied)(recoveryState := idle)
      }
    }
  }

  enqPtr.io.needAlloc         := io.enq.needAlloc
  enqPtr.io.deqPtr            := commit.io.deqPtr
  enqPtr.io.deqCount          := commit.io.deqCount
  enqPtr.io.rewind.valid      := io.redirectIn.valid
  enqPtr.io.rewind.bits       := AnsRobPtr.fromUInt(io.redirectIn.bits.robIdx, config) +
    Mux(io.redirectIn.bits.flushItself, 0.U, 1.U)
  enqPtr.io.blocked           := recovering || boundaryPcPending || boundary.io.boundaryProtectionActive || !rab.io.canAccept || banks
    .map(_.io.hasBlockBackward)
    .reduce(_ || _)
  io.enq.canAcceptForDispatch := enqPtr.io.canAcceptForDispatch
  io.enq.isEmpty              := enqPtr.io.isEmpty

  val accepted     = io.enq.req.map(r => r.valid && io.enq.canAcceptForDispatch)
  val pointers     = io.enq.req.map(r => AnsRobPtr.fromUInt(r.bits.robIdx, config))
  for (lane <- 0 until config.renameWidth) {
    val req = io.enq.req(lane).bits
    when(accepted(lane)) {
      when(req.hasException || req.replayInst || req.commitSelfFlush || req.isControlFlow || req.isWfi) {
        assert(
          req.group.retireCount === 1.U,
          "precise event/control instruction must have a singleton architectural group",
        )
      }
    }
  }
  val wbPreprocess = Module(new AnsRobWbPreprocess(params, config))
  wbPreprocess.io.in       := io.writeback
  wbPreprocess.io.redirect := io.redirectIn
  val wb     = wbPreprocess.io.out
  val liveWb = Wire(chiselTypeOf(wb))
  for (port <- 0 until config.writebackPorts) {
    val ptr      = AnsRobPtr.fromUInt(wb(port).bits.robIdx, config)
    val distance = (ptr.toUInt - commit.io.deqPtr.toUInt)(config.ptrWidth - 1, 0)
    val killed   = io.redirectIn.valid &&
      ptr.needFlush(AnsRobPtr.fromUInt(io.redirectIn.bits.robIdx, config), io.redirectIn.bits.flushItself)
    liveWb(port)       := wb(port)
    liveWb(port).valid := wb(port).valid && distance < enqPtr.io.occupancy && !killed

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
    candidate.bits.trapValue     := req.trapPayload
    val cause = ansercore.backend.exu.csr.AnsExceptionCause.code(req.exceptionBits)
    candidate.bits.tvalIsPcRelative := req.hasException && (cause === 0.U || cause === 1.U || cause === 12.U)
    candidate.bits.replayInst       := req.replayInst
    candidate.bits.flushPipe        := req.commitSelfFlush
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
  commitBuffer.io.seek.valid := !io.redirectIn.valid &&
    ((recoveryState === waitRenameRestore && io.restoreDone) || recoveryState === replaySurvivingMappings)
  commitBuffer.io.seek.bits  := Mux(
    recoveryState === waitRenameRestore,
    Mux(snapshot.valid, snapshot.bits.robPtr, commit.io.deqPtr),
    walkPtr + walkCount,
  )
  val walkPtrs = (0 until config.walkWidth).map(i => walkPtr + i.U)
  for ((bank, bankIndex) <- banks.zipWithIndex) {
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
  commitBuffer.io.current    := VecInit(banks.map(_.io.commitData))
  commitBuffer.io.next       := VecInit(banks.map(_.io.nextCommitData))
  commit.io.candidates       := commitBuffer.io.entries
  commit.io.lineTag          := commitBuffer.io.lineTag
  commit.io.lineValid        := commitBuffer.io.valid
  commit.io.consumed         := commitBuffer.io.consumed
  commit.io.blocked          := recovering || boundary.io.hasSavedBoundary || boundaryPcPending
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
  io.pcQuery := commit.io.pcQuery
  val pcSequential = RegEnable(commit.io.pcQuery.bits.successor, commit.io.pcQuery.valid)
  val pcResponse   = io.pcResponse.valid
  val resolvedPc   = io.pcResponse.bits
  assert(pcResponse === RegNext(commit.io.pcQuery.valid, false.B), "retirement PC response must take exactly one cycle")
  boundaryPcPending := commit.io.boundary.valid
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
    !recovering && !boundary.io.hasSavedBoundary && !boundaryPcPending && !pcResponse && !io.csr.criticalErrorState
  boundary.io.capture.valid := boundaryPcPending
  boundary.io.capture.bits.elements.foreach { case (name, data) =>
    pendingContext.elements.get(name).foreach(data := _)
  }
  boundary.io.capture.bits.pc := resolvedPc
  boundary.io.capture.bits.trapValue := Mux(
    pendingContext.tvalIsPcRelative,
    resolvedPc + pendingContext.trapValue,
    pendingContext.trapValue,
  )
  when(emptyInterrupt) {
    boundary.io.capture                       := 0.U.asTypeOf(boundary.io.capture)
    boundary.io.capture.valid                 := true.B
    boundary.io.capture.bits.flushStartRobIdx := commit.io.deqPtr.toUInt
    boundary.io.capture.bits.pc               := archNextPc.bits
  }
  boundary.io.interrupt := io.csr.interrupt
  io.csr.trapRequest <> boundary.io.trapRequest
  boundary.io.trapResponse <> io.csr.trapResponse
  boundary.io.flushAccepted := io.flushAccepted
  io.preciseBoundaryPending := boundary.io.boundaryProtectionActive || commit.io.boundary.valid || boundaryPcPending
  io.nonSpecHead.valid := liveHead.valid && liveHead.robIdx === commit.io.deqPtr.toUInt && liveHead.allEnqueued &&
    (!liveHead.needFlush || (exceptionGen.io.out.valid &&
      exceptionGen.io.out.bits.robIdx === commit.io.deqPtr.toUInt &&
      !exceptionGen.io.out.bits.exceptionBits.orR && !exceptionGen.io.out.bits.replayInst)) && !recovering && !boundary.io.boundaryProtectionActive && !boundaryPcPending
  io.nonSpecHead.bits := commit.io.deqPtr.toUInt
  exceptionGen.io.redirect := io.redirectIn
  for (i <- liveWb.indices) {
    exceptionGen.io.writeback(i).valid := liveWb(i).valid
    exceptionGen.io.writeback(i).bits.fromFull(liveWb(i).bits)
  }
  exceptionGen.io.retireBase := commit.io.deqPtr.toUInt
  exceptionGen.io.retireCount := commit.io.deqCount

  io.commits             := commit.io.commits
  io.commits.isWalk      := recoveryState === replaySurvivingMappings && !io.redirectIn.valid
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
  rab.io.startWalk.valid := recoveryState === waitRenameRestore && io.restoreDone && !io.redirectIn.valid
  rab.io.startWalk.bits  := Mux(snapshot.valid, snapshot.bits.rabPtr, rab.io.deqPtr)
  rab.io.walkSize        := sumCounts(
    io.commits.walkInfo
      .zip(io.commits.walkValid)
      .map { case (info, valid) => Mux(valid, info.realDestSize, 0.U) }
  )
  rab.io.walkLast        := recoveryState === replaySurvivingMappings && walkRemaining <= config.walkWidth.U
  rab.io.finish          := recoveryState === replaySurvivingMappings && rab.io.walkEnd && !io.redirectIn.valid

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
  io.debug.recovering   := recovering || boundary.io.boundaryProtectionActive
}
