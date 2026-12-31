// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._
import ansercore.backend.datapath._

/** Scalar ROB: ordered retirement and phased recovery of speculative rename state. */
class ROB(
  val params:            BundleParams          = BundleParams(),
  val writebackPorts:    Int                   = 1,
  val writebackTopology: Option[ROBWBTopology] = None,
) extends Module {
  private val config = ROBParams.from(params, writebackPorts, writebackTopology)
  val io             = IO(new ROBIO(params, config))
  val enqPtr         = Module(new ROBEnqPtr(config))
  val banks          = Seq.tabulate(config.bankCount)(i => Module(new ROBBank(params, config, i)))
  val commit         = Module(new ROBCommit(params, config))
  val commitBuffer   = Module(new ROBCommitBuffer(params, config))
  val exceptionGen   = Module(new ROBExceptionGen(params, config))
  val boundary       = Module(new ROBBoundary(params))
  val rab            = Module(new ROBRAB(params, config, earlyRequests = true))

  // Keep eight-lane destination and architectural counts to three adder levels.
  private def sumCounts(values: Seq[UInt]): UInt = {
    if (values.size == 1) values.head
    else {
      val (left, right) = values.splitAt(values.size / 2)
      sumCounts(left) +& sumCounts(right)
    }
  }

  val boundaryPCPending = RegInit(false.B)

  // Drain already retired destinations, then overlap ROB scanning with the rename restore.
  val idle :: drain :: recover :: Nil = Enum(3)
  val recoveryState                   = RegInit(idle)
  val redirectBroadcastPending        = RegInit(false.B)
  val retainedTail                    = RegInit(0.U.asTypeOf(new ROBPtr(config)))
  val walkPtr                         = RegInit(0.U.asTypeOf(new ROBPtr(config)))
  val restoreOutstanding              = RegInit(false.B)
  val restoreSeen                     = RegInit(false.B)
  val scanDone                        = RegInit(false.B)
  val finishPending                   = RegInit(false.B)

  val redirect   = io.redirectIn.valid
  val recovering = recoveryState =/= idle || redirect || redirectBroadcastPending
  io.recovering := recovering || boundary.io.boundaryProtectionActive

  // The snapshot directory registered its selection on the broadcast edge. Both FIFOs and
  // Rename sample the same selection here; the fallback RAB head includes the entire drain.
  // Drain blocks new retirement. Only credits registered before this cycle can remain.
  val startRecovery = recoveryState === drain && !redirect && !rab.io.hasPending && io.commitSafeNext
  val snapshot      = io.snapshotRestore
  val robBase       = Mux(snapshot.valid, snapshot.bits.robPtr, commit.io.deqPtr)
  io.restore             := startRecovery
  rab.io.startWalk.valid := startRecovery
  rab.io.startWalk.bits  := Mux(snapshot.valid, snapshot.bits.rabPtr, rab.io.deqPtr)

  val active     = recoveryState === recover && !redirect
  val restoreAck = active && restoreOutstanding && io.restoreDone
  rab.io.replayPermit := active && (restoreSeen || restoreAck) && !finishPending

  // Each seek supplies the next cycle's live bank reads, including the row across a wrap.
  // A zero-length interval still reports one empty final beat.
  val scanFire      = active && !scanDone
  val walkRemaining = (retainedTail.toUInt - walkPtr.toUInt)(config.ptrWidth - 1, 0)
  val walkCount     = Mux(walkRemaining > config.walkWidth.U, config.walkWidth.U, walkRemaining)
  val lastScan      = scanFire && walkRemaining <= config.walkWidth.U
  val nextWalkPtr   = walkPtr + walkCount
  commitBuffer.io.head       := commit.io.deqPtr
  commitBuffer.io.recovering := recovering
  commitBuffer.io.retired    := commit.io.retiredSlots
  commitBuffer.io.seek.valid := startRecovery || (scanFire && !lastScan)
  commitBuffer.io.seek.bits  := Mux(startRecovery, robBase, nextWalkPtr)
  rab.io.walkLast            := lastScan

  // Confirm after the final send: RAB truncates at the advanced pointer, the last RAT
  // write lands on this edge, and the shared read port must be back at the retirement head.
  val head            = commit.io.deqPtr
  val consumedPrefix  = VecInit((0 until config.bankCount).map(i => i.U < head.bank))
  val commitHeadReady = commitBuffer.io.valid && commitBuffer.io.lineTag === Cat(head.flag, head.row) &&
    commitBuffer.io.consumed.asUInt === consumedPrefix.asUInt
  val finish          = active && finishPending && restoreSeen && scanDone &&
    rab.io.walkEnd && io.replayIdle && commitHeadReady
  rab.io.finish := finish
  when(recoveryState === drain) {
    assert(!commit.io.retiredSlots.asUInt.orR && !rab.io.commitSize.orR, "new retirement during drain")
    assert(rab.io.commitEnd === !rab.io.pending.orR, "RAB drain budget mismatch")
  }
  when(active) {
    assert(io.replayIdle === io.replaySafeNext, "replay status changed during recovery")
  }
  assert(!(startRecovery && finish), "restore and finish must be mutually exclusive")
  when(finish) {
    assert(!restoreOutstanding && !rab.io.pending.orR && !rab.io.rabCommits.isWalk, "unfinished RAB recovery")
    assert(io.commitSafeNext && io.replaySafeNext, "rename updates still pending at recovery completion")
  }

  when(boundary.io.flush.valid && io.flushAccepted)(redirectBroadcastPending := true.B)
  when(redirect) {
    redirectBroadcastPending := false.B
    retainedTail             := ROBPtr.fromUInt(io.redirectIn.bits.robIdx, config) +
      Mux(io.redirectIn.bits.flushItself, 0.U, 1.U)
  }
  when(redirect || finish) {
    recoveryState      := Mux(redirect, drain, idle)
    restoreOutstanding := false.B
    restoreSeen        := false.B
    scanDone           := false.B
    finishPending      := false.B
  }.elsewhen(startRecovery) {
    recoveryState      := recover
    restoreOutstanding := true.B
    walkPtr            := robBase
  }.elsewhen(active) {
    when(restoreAck) {
      restoreOutstanding := false.B
      restoreSeen        := true.B
    }
    when(scanFire) {
      walkPtr  := nextWalkPtr
      scanDone := lastScan
    }
    when(rab.io.walkWillEnd)(finishPending := true.B)
  }

  enqPtr.io.needAlloc         := io.enq.needAlloc
  enqPtr.io.deqPtr            := commit.io.deqPtr
  enqPtr.io.nextHead          := commit.io.nextHead
  enqPtr.io.deqCount          := commit.io.deqCount
  enqPtr.io.rewind.valid      := io.redirectIn.valid
  enqPtr.io.rewind.bits       := ROBPtr.fromUInt(io.redirectIn.bits.robIdx, config) +
    Mux(io.redirectIn.bits.flushItself, 0.U, 1.U)
  enqPtr.io.blocked           := recovering || boundaryPCPending || boundary.io.boundaryProtectionActive || banks
    .map(_.io.hasBlockBackward)
    .reduce(_ || _)
  io.enq.canAcceptForDispatch := enqPtr.io.canAcceptForDispatch && rab.io.canAccept
  io.enq.isEmpty              := enqPtr.io.isEmpty

  val accepted     = io.enq.req.map(r => r.valid && io.enq.canAcceptForDispatch)
  val pointers     = io.enq.req.map(r => ROBPtr.fromUInt(r.bits.robIdx, config))
  for (lane <- 0 until config.renameWidth) {
    val req = io.enq.req(lane).bits
    when(accepted(lane)) {
      when(req.hasException || req.replayInst || req.commitSelfFlush || req.isControlFlow || req.isWFI) {
        assert(
          req.group.retireCount === 1.U,
          "precise event/control instruction must have a singleton architectural group",
        )
      }
    }
  }
  val wbPreprocess = Module(new ROBWBPreprocess(params, config))
  wbPreprocess.io.in       := io.writeback
  wbPreprocess.io.redirect := io.redirectIn
  val wb       = wbPreprocess.io.out
  val windowWB = Wire(chiselTypeOf(wb))
  for (port <- 0 until config.writebackPorts) {
    val ptr      = ROBPtr.fromUInt(wb(port).bits.robIdx, config)
    val distance = (ptr.toUInt - commit.io.deqPtr.toUInt)(config.ptrWidth - 1, 0)
    // The live window is shorter than one wrap. Compare the two bounds in
    // parallel rather than subtracting the head before comparing occupancy.
    val inWindow = !ptr.isBefore(commit.io.deqPtr) && ptr.isBefore(enqPtr.io.enqPtr)
    when(wb(port).valid) {
      assert(inWindow === (distance < enqPtr.io.occupancy), "writeback window disagrees with ROB occupancy")
    }
    // Each consumer already checks this cycle's redirect. In a bank the
    // generation, row and bank must all match, so killing the resident row
    // also suppresses every completion for it. Do not serialize this check
    // with the port hit logic. The prior-cycle filter remains in preprocessing.
    windowWB(port)                        := wb(port)
    windowWB(port).valid                  := wb(port).valid && inWindow
    exceptionGen.io.writeback(port).valid := windowWB(port).valid
    exceptionGen.io.writeback(port).bits.fromFull(wb(port).bits)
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
    val cause = ansercore.backend.exu.csr.ExceptionCause.code(req.exceptionBits)
    candidate.bits.tvalIsPCRelative := req.hasException && (cause === 0.U || cause === 1.U || cause === 12.U)
    candidate.bits.replayInst       := req.replayInst
    candidate.bits.flushPipe        := req.commitSelfFlush
    when(accepted(lane) && req.snapshotFirst) {
      io.snapshotCapture.valid       := true.B
      io.snapshotCapture.bits.slot   := req.snapshotSlot
      io.snapshotCapture.bits.robPtr := ROBPtr.fromUInt(req.robIdx, config)
      io.snapshotCapture.bits.rabPtr := rab.io.enqPtr +
        PopCount((0 until lane).map(i => io.enq.needAlloc(i) && io.enq.req(i).bits.needWriteRF))
    }
  }

  val walkPtrs = (0 until config.walkWidth).map(i => walkPtr + i.U)
  for ((bank, bankIndex) <- banks.zipWithIndex) {
    bank.io.head      := commit.io.deqPtr
    bank.io.occupancy := enqPtr.io.occupancy
    bank.io.readRowOH := commitBuffer.io.readRowOH
    bank.io.writeback := windowWB
    bank.io.redirect  := io.redirectIn
    for (row <- 0 until config.bankEntries) {
      bank.io.clear(row) := commit.io.retiredSlots(bankIndex) && commit.io.deqPtr.row === row.U
    }

    // A bank sees at most one group. The first candidate identifies the
    // row before acceptance, the last accepted member determines its end PC.
    val candidates    = io.enq.needAlloc.zip(pointers).map { case (valid, p) => valid && p.bank === bankIndex.U }
    val hits          = io.enq.req.zip(pointers).map { case (req, ptr) => req.valid && ptr.bank === bankIndex.U }
    val requests      = hits.zip(io.enq.req.map(_.bits))
    val firstOH       = PriorityEncoderOH(VecInit(candidates).asUInt)
    val lastOH        = Reverse(PriorityEncoderOH(Reverse(VecInit(hits).asUInt)))
    val first         = Mux1H(firstOH, io.enq.req.map(_.bits))
    val last          = Mux1H(lastOH, io.enq.req.map(_.bits))
    // Every earlier member of the same group is accepted with the last one.
    val prefixDests   = candidates.indices.map { i =>
      PopCount((0 to i).map(k => candidates(k) && io.enq.req(k).bits.needWriteRF))
    }
    // Each accepted prefix changes only the bits flipped by this increment.
    // XOR the selected changes to get its final count without a priority mux.
    val changes       = prefixDests.indices.map { i =>
      val previous = if (i == 0) 0.U else prefixDests(i - 1)
      Mux(hits(i), prefixDests(i) ^ previous, 0.U)
    }
    val incomingDests = VecInit(changes.map(_.pad(params.uop.archDestCountWidth))).reduceTree(_ ^ _)
    assert(incomingDests === Mux1H(lastOH, prefixDests), "destination increments disagree with the accepted prefix")
    bank.io.writeAddr       := ROBPtr.fromUInt(first.robIdx, config).row
    bank.io.writeData.valid := io.enq.canAcceptForDispatch && VecInit(hits).asUInt.orR
    val entry = bank.io.writeData.bits
    entry               := 0.U.asTypeOf(entry)
    entry.valid         := true.B
    entry.allocFlag     := ROBPtr.fromUInt(first.robIdx, config).flag
    entry.lastIsRVC     := last.lastIsRVC
    entry.ftqPtr        := last.ftqPtr
    entry.ftqOffset     := last.lastOffset
    entry.commitType    := first.commitType
    entry.group         := first.group
    entry.enqueuedUops  := last.robUopIdx +& 1.U
    entry.pendingWB     := first.group.numWB
    entry.realDestSize  := incomingDests
    entry.needFlush     := requests
      .map { case (hit, req) =>
        hit && (req.hasException || req.replayInst || req.commitSelfFlush)
      }
      .reduce(_ || _)
    entry.fpWen         := requests.map { case (hit, req) => hit && req.fpWen }.reduce(_ || _)
    entry.flushPipe     := requests.map { case (hit, req) => hit && req.commitSelfFlush }.reduce(_ || _)
    entry.blockBackward := requests.map { case (hit, req) => hit && req.blockBackward }.reduce(_ || _)
    entry.isWFI         := first.isWFI

    // The dynamic read is an assertion-only reference, never a write-data source.
    val previous     = bank.io.updateData
    val continuing   = previous.valid && previous.robIdx === first.robIdx
    val oldUops      = Mux(continuing, previous.enqueuedUops, 0.U)
    val acceptedUops = oldUops +& PopCount(hits)
    val destCount    = Mux(continuing, previous.realDestSize, 0.U) +& incomingDests
    when(bank.io.writeData.valid) {
      assert(
        incomingDests === PopCount(requests.map { case (hit, req) => hit && req.needWriteRF }),
        "destination prefix crossed a stalled lane",
      )
      assert((firstOH & VecInit(hits).asUInt).orR, "oldest ROB bank candidate did not fire")
      assert(acceptedUops === entry.enqueuedUops, "last accepted member is not contiguous")
      assert(
        first.group.numUops =/= 0.U && first.group.numUops <= params.uop.maxUopsPerEntry.U,
        "invalid ROB group size",
      )
      assert(first.group.numWB <= params.uop.maxWBPerEntry.U, "ROB completion capacity exceeded")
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
          previous.allocFlag === ROBPtr.fromUInt(first.robIdx, config).flag,
          "continued ROB group changed generation",
        )
        assert(previous.group.asUInt === first.group.asUInt, "continued ROB group description mismatch")
        assert(previous.ftqPtr === first.ftqPtr, "continued ROB group crossed FTQ entries")
        when(first.group.retireCount === 1.U) {
          assert(
            previous.ftqOffset === first.lastOffset && previous.lastIsRVC === first.lastIsRVC,
            "micro-operations changed architectural PC",
          )
        }
      }
      for (((hit, req), lane) <- requests.zipWithIndex) {
        when(hit) {
          assert(req.ftqPtr === first.ftqPtr, "ROB group crossed FTQ entries")
          when(first.group.retireCount === 1.U) {
            assert(
              req.lastOffset === first.lastOffset && req.lastIsRVC === first.lastIsRVC,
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
  commit.io.blocked          := recovering || boundary.io.hasSavedBoundary || boundaryPCPending
  commit.io.nonSpecBusy      := io.nonSpecBusy
  commit.io.mmioBusy         := io.lsq.mmioBusy
  commit.io.interruptPending := io.csr.interrupt.valid
  commit.io.wfiEvent         := io.csr.wfiEvent
  commit.io.criticalError    := io.csr.criticalErrorState
  commit.io.oldestException  := exceptionGen.io.out
  // Walk may span two rows; reuse the same parallel reads without widening the retirement cache.
  val walkBanks   = VecInit((0 until config.bankCount).map(i => Mux(i.U < walkPtr.bank, nextLine(i), currentLine(i))))
  val walkEntries = VecInit(walkPtrs.map(ptr => walkBanks(ptr.bank)))
  val walkSizes   = VecInit(banks.zipWithIndex.map { case (bank, i) =>
    Mux(i.U < walkPtr.bank, bank.io.nextWalkDestSize, bank.io.walkDestSize)
  })
  val liveHead    = currentLine(commit.io.deqPtr.bank)
  io.pcQuery := commit.io.pcQuery
  val pcResponse = io.pcResponse.valid
  val resolvedPC = io.pcResponse.bits
  assert(pcResponse === RegNext(commit.io.pcQuery.valid, false.B), "retirement PC response must take exactly one cycle")
  boundaryPCPending := commit.io.boundary.valid
  val pendingContext = RegEnable(commit.io.boundary.bits, commit.io.boundary.valid)
  boundary.io.capture.valid                 := boundaryPCPending
  boundary.io.capture.bits.elements.foreach { case (name, data) =>
    pendingContext.elements.get(name).foreach(data := _)
  }
  boundary.io.capture.bits.pc               := resolvedPC
  boundary.io.capture.bits.fault            := pendingContext.fault || io.pcResponseFault.orR
  boundary.io.capture.bits.cause            := Mux(pendingContext.fault, pendingContext.cause, io.pcResponseFault)
  boundary.io.capture.bits.resumeSequential := io.pcResponseIsSequential
  // Relative payloads only describe the first or second half of an instruction.
  // Generate all carries in parallel; the absolute trap value never enters the adder.
  val relativeValue = Mux(pendingContext.trapValue(1), PCStep.by(resolvedPC, 2), resolvedPC)
  when(boundaryPCPending && pendingContext.tvalIsPCRelative) {
    assert(pendingContext.trapValue === 0.U || pendingContext.trapValue === 2.U, "unknown fetch fault offset")
    assert(relativeValue === resolvedPC + pendingContext.trapValue, "incorrect faulting halfword address")
  }
  boundary.io.capture.bits.trapValue := Mux(
    !pendingContext.fault && io.pcResponseFault.orR,
    resolvedPC,
    Mux(pendingContext.tvalIsPCRelative, relativeValue, pendingContext.trapValue),
  )
  boundary.io.interrupt              := io.csr.interrupt
  io.csr.trapRequest                 <> boundary.io.trapRequest
  boundary.io.trapResponse           <> io.csr.trapResponse
  boundary.io.flushAccepted          := io.flushAccepted
  io.preciseBoundaryPending          := boundary.io.boundaryProtectionActive || commit.io.boundary.valid || boundaryPCPending || redirectBroadcastPending
  // The registered head already includes prior admissions. A contiguous group becomes
  // complete as soon as its last member is admitted, independently of the bank update mux.
  val cachedHead                          = commitBuffer.io.entries(head.bank)
  val cachedLive                          = commitBuffer.io.valid && cachedHead.valid && cachedHead.allocFlag === head.flag
  val atHead                              = io.enq.req.map(_.bits.robIdx === head.toUInt)
  val endsGroup                           = io.enq.req.map(r => r.bits.robUopIdx +& 1.U === r.bits.group.numUops)
  val raisesEvent                         = io.enq.req.map(r => r.bits.hasException || r.bits.replayInst || r.bits.commitSelfFlush)
  def acceptedHead(mask: Seq[Bool]): Bool =
    VecInit(accepted.indices.map(i => accepted(i) && atHead(i) && mask(i))).asUInt.orR
  val headCompleted                       = acceptedHead(endsGroup)
  val headEnqEvent                        = acceptedHead(raisesEvent)
  val headReady                           = (cachedLive && cachedHead.allEnqueued) || headCompleted
  // At the retirement head a matching completion is live iff the ROB
  // is nonempty. Recovery suppresses the request, including on redirect.
  val currentEvent                        = exceptionGen.io.out
  val currentHit                          = currentEvent.valid && currentEvent.bits.robIdx === head.toUInt
  val sealedHead                          = currentHit && currentEvent.bits.faultFinal
  val atHeadWB                            = wb.map(w => w.valid && w.bits.robIdx === head.toUInt)
  val wbAllowed                           = !enqPtr.io.isEmpty && !sealedHead
  val wbFault                             = wbAllowed && wb
    .zip(atHeadWB)
    .map { case (w, hit) =>
      hit && (w.bits.exceptionBits.orR || w.bits.replayInst)
    }
    .reduce(_ || _)
  val wbFlush                             = wbAllowed && wb.zip(atHeadWB).map { case (w, hit) => hit && w.bits.flushPipe }.reduce(_ || _)
  val fault                               = wbFault || (currentHit && (currentEvent.bits.exceptionBits.orR || currentEvent.bits.replayInst))
  val headBlocked                         = (cachedLive && cachedHead.needFlush) || headEnqEvent || wbFault || wbFlush
  val flushOnly                           = (currentHit || wbFlush) && !fault
  val allowHead                           = !recovering && !boundary.io.boundaryProtectionActive && !boundaryPCPending
  io.nonSpecHead.valid := allowHead && headReady && (!headBlocked || flushOnly)
  // A maintenance instruction is a singleton and has already passed issue.
  // Its permit cannot depend on any admissions in the current Dispatch group.
  // Keep the same head, boundary and live writeback checks as nonSpecHead.
  val residentReady   = cachedLive && cachedHead.allEnqueued
  val residentBlocked = cachedHead.needFlush || wbFault || wbFlush
  io.maintenanceHeadReady      := allowHead && residentReady && (!residentBlocked || flushOnly)
  when(allowHead) {
    assert(
      (wbFault || wbFlush) === exceptionGen.io.headWBEvent && flushOnly === exceptionGen.io.headFlushOnly,
      "direct head check disagrees with filtered completion events",
    )
    val bypassReady = liveHead.valid && liveHead.robIdx === head.toUInt && liveHead.allEnqueued
    assert(headReady === bypassReady, "head admission differs from live bank")
    when(bypassReady) {
      assert(headBlocked === liveHead.needFlush, "head exception differs from live bank")
    }
  }
  when(io.nonSpecHead.valid) {
    assert(!commit.io.boundary.bits.fault && !commit.io.boundary.bits.replay, "non-speculative issue crossed a fault")
  }
  io.nonSpecHead.bits          := commit.io.deqPtr.toUInt
  exceptionGen.io.redirect     := io.redirectIn
  exceptionGen.io.retireBase   := commit.io.deqPtr.toUInt
  exceptionGen.io.retiredSlots := commit.io.retiredSlots

  io.commits           := commit.io.commits
  io.commits.isWalk    := scanFire
  for (lane <- 0 until config.walkWidth) {
    io.commits.walkValid(lane)             := io.commits.isWalk && lane.U < walkRemaining
    io.commits.walkInfo(lane).realDestSize := walkSizes(walkPtrs(lane).bank)
    when(io.commits.walkValid(lane)) {
      assert(
        io.commits.walkInfo(lane).realDestSize === walkEntries(lane).realDestSize,
        "walk bypass changed destination count",
      )
      assert(
        walkEntries(lane).valid && walkEntries(lane).robIdx === walkPtrs(lane).toUInt,
        "Walk crossed a missing ROB entry",
      )
    }
  }
  rab.io.needAlloc.get := io.enq.needAlloc
  rab.io.demand        := PopCount(io.enq.needAlloc)
  // Prepare physical prefixes before the retirement decision. A prefix ends at
  // the last retired bank and cannot contain more than commitWidth live entries.
  val slots       = commit.io.retiredSlots
  val commitSizes = commitBuffer.io.entries.zip(commitBuffer.io.consumed).map { case (e, used) =>
    Mux(used, 0.U, e.realDestSize)
  }
  rab.io.commitSize := Mux1H(slots.indices.map { b =>
    val last = slots(b) && (if (b + 1 == slots.size) true.B else !slots(b + 1))
    last -> sumCounts(commitSizes.take(b + 1).takeRight(config.commitWidth))
  })
  assert(
    rab.io.commitSize === sumCounts(
      io.commits.info
        .zip(io.commits.commitValid)
        .map { case (info, valid) => Mux(valid, info.realDestSize, 0.U) }
    ),
    "retirement credit does not match the packed destinations",
  )
  rab.io.recovering := recovering
  rab.io.redirect   := io.redirectIn.valid
  // Walk may span two rows. Only the ordered trace needs a barrel rotation.
  val headLine                                        = Cat(walkPtr.flag, walkPtr.row)
  val tailLine                                        = Cat(retainedTail.flag, retainedTail.row)
  val sameLine                                        = headLine === tailLine
  val adjacent                                        = (headLine +% 1.U) === tailLine
  val walkAmounts                                     = walkSizes.zipWithIndex.map { case (size, b) =>
    val fromStart = b.U >= walkPtr.bank
    val beforeEnd = b.U < retainedTail.bank
    // Same row: intersection. Adjacent rows: union. A more distant
    // tail leaves a complete line, even across a generation wrap.
    val covered   = Mux(sameLine, fromStart && beforeEnd, !adjacent || fromStart || beforeEnd)
    Mux(scanFire && covered, size, 0.U)
  }
  // Defer carry propagation until there are just two partial sums.
  private def compressCounts(values: Seq[UInt]): UInt = {
    val width = config.rabWalkCountWidth
    if (values.size <= 2) values.reduce(_ +% _)
    else {
      val reduced = values
        .grouped(3)
        .flatMap {
          case Seq(a, b, c) =>
            val ab    = a ^ b
            val carry = ((a & b) | (ab & c)) << 1
            Seq(ab ^ c, carry(width - 1, 0))
          case rest         => rest
        }
        .toSeq
      compressCounts(reduced)
    }
  }
  rab.io.walkSize := compressCounts(walkAmounts.map(_.pad(config.rabWalkCountWidth)))
  assert(
    rab.io.walkSize === sumCounts(
      io.commits.walkInfo
        .zip(io.commits.walkValid)
        .map { case (info, valid) => Mux(valid, info.realDestSize, 0.U) }
    ),
    "walk credit does not match the ordered destinations",
  )

  io.rabCommits         := rab.io.rabCommits
  io.robDeqPtr          := commit.io.deqPtr
  io.flushOut           := boundary.io.flush
  io.lsq.lcommit        := PopCount(io.commits.info.zip(io.commits.commitValid).map { case (entry, valid) =>
    valid && (entry.commitType === CommitType.Load.U || entry.commitType === CommitType.Atomic.U)
  })
  io.lsq.scommit        := PopCount(io.commits.info.zip(io.commits.commitValid).map { case (entry, valid) =>
    valid && (entry.commitType === CommitType.Store.U || entry.commitType === CommitType.Atomic.U)
  })
  io.lsq.deqCount       := commit.io.deqCount
  io.lsq.pendingPtr     := commit.io.deqPtr
  io.csr.fflags.valid   := io.commits.info.zip(io.commits.commitValid).map { case (e, v) => v && e.wflags }.reduce(_ || _)
  io.csr.fflags.bits    := io.commits.info
    .zip(io.commits.commitValid)
    .map { case (e, v) => Mux(v && e.wflags, e.fflags, 0.U) }
    .reduce(_ | _)
  io.csr.dirtyFS        := io.commits.info.zip(io.commits.commitValid).map { case (e, v) => v && e.fpWen }.reduce(_ || _)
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
