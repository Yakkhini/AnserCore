package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

/** Scalar ROB: ordered retirement and phased recovery of speculative rename state. */
class AnsRob(val params: BundleParams = BundleParams(), val writebackPorts: Int = 1) extends Module {
  private val config = AnsRobParams.from(params, writebackPorts)
  val io             = IO(new AnsRobIO(params, config))
  val enqPtr         = Module(new AnsRobEnqPtr(config))
  val banks          = Seq.fill(config.bankCount)(Module(new AnsRobBank(params, config)))
  val commit         = Module(new AnsRobCommit(params, config))
  val exceptionGen   = Module(new AnsRobExceptionGen(params, config))
  val rab            = Module(new AnsRobRab(params, config))

  val idle :: drain :: restore :: waitRestore :: walk :: settle :: Nil = Enum(6)
  val state                                                            = RegInit(idle)
  val flushPending                                                     = RegInit(false.B)
  val retainedTail                                                     = RegInit(0.U.asTypeOf(new AnsRobPtr(config)))
  val walkPtr                                                          = RegInit(0.U.asTypeOf(new AnsRobPtr(config)))
  val settleCount                                                      = RegInit(0.U(2.W))
  val snapshot                                                         = RegInit(0.U.asTypeOf(io.snapshotRestore))
  val recovering                                                       = state =/= idle || io.redirectIn.valid || flushPending
  io.recovering := recovering
  io.restore    := state === restore && !io.redirectIn.valid

  when(commit.io.flush.valid)(flushPending := true.B)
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
          walkPtr := Mux(snapshot.valid, AnsRobPtr.fromUInt(snapshot.bits.robIdx, config), commit.io.deqPtr)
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
  enqPtr.io.blocked           := recovering || !rab.io.canAccept || banks.map(_.io.hasBlockBackward).reduce(_ || _)
  io.enq.canAccept            := enqPtr.io.canAccept
  io.enq.canAcceptForDispatch := enqPtr.io.canAcceptForDispatch
  io.enq.isEmpty              := enqPtr.io.isEmpty
  io.robFull                  := enqPtr.io.isFull

  val accepted = io.enq.req.map(r => r.valid && io.enq.canAcceptForDispatch)
  val pointers = io.enq.req.map(r => AnsRobPtr.fromUInt(r.bits.robIdx, config))
  val wb       = RegInit(0.U.asTypeOf(io.writeback))
  wb := io.writeback
  val liveWb = Wire(chiselTypeOf(wb))
  for (port <- 0 until config.writebackPorts) {
    val ptr      = AnsRobPtr.fromUInt(wb(port).bits.robIdx, config)
    val distance = (ptr.asUInt - commit.io.deqPtr.asUInt)(config.ptrWidth - 1, 0)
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

  io.snapshotCapture := 0.U.asTypeOf(io.snapshotCapture)
  for (lane <- 0 until config.renameWidth) {
    val req = io.enq.req(lane).bits
    io.enq.resp(lane)         := req.robIdx
    enqPtr.io.enq(lane).valid := accepted(lane)
    enqPtr.io.enq(lane).bits  := pointers(lane)
    rab.io.enq(lane).valid    := accepted(lane)
    rab.io.enq(lane).bits     := req
    val candidate = exceptionGen.io.enq(lane)
    candidate                    := 0.U.asTypeOf(candidate)
    candidate.valid              := accepted(lane) && (req.hasException || req.replayInst || req.commitSelfFlush)
    candidate.bits.robIdx        := req.robIdx
    candidate.bits.exceptionBits := req.exceptionBits
    candidate.bits.trapValue     := req.pc
    candidate.bits.replayInst    := req.replayInst
    candidate.bits.flushPipe     := req.commitSelfFlush
    when(accepted(lane) && req.snapshotFirst) {
      io.snapshotCapture.valid       := true.B
      io.snapshotCapture.bits.slot   := req.snapshotSlot
      io.snapshotCapture.bits.robIdx := req.robIdx
      io.snapshotCapture.bits.rabPtr := rab.io.enqPtr +
        PopCount((0 until lane).map(i => accepted(i) && io.enq.req(i).bits.needWriteRf))
    }
  }

  val scanBase = Mux(state === walk, walkPtr, commit.io.deqPtr)
  val scanPtrs = (0 until config.bankCount).map(i => scanBase + i.U)
  for ((bank, bankIndex) <- banks.zipWithIndex) {
    val readHit = scanPtrs.map(_.bank === bankIndex.U)
    bank.io.readAddr  := Mux1H(readHit, scanPtrs.map(_.row))
    bank.io.writeback := liveWb
    bank.io.redirect  := io.redirectIn
    for (row <- 0 until config.bankEntries) {
      bank.io.clear(row) := (0 until config.commitWidth)
        .map { lane =>
          val ptr = commit.io.deqPtr + lane.U
          commit.io.commits.commitValid(lane) && ptr.bank === bankIndex.U && ptr.row === row.U
        }
        .reduce(_ || _)
    }

    val hits            = accepted.zip(pointers).map { case (fire, ptr) => fire && ptr.bank === bankIndex.U }
    val requests        = hits.zip(io.enq.req.map(_.bits))
    val first           = PriorityMux(requests)
    val last            = PriorityMux(requests.reverse)
    val previous        = bank.io.updateData
    val continuing      = previous.valid && previous.robIdx === first.robIdx
    val members         = requests.map { case (hit, req) => Mux(hit, UIntToOH(req.robUopIdx, params.renameWidth), 0.U) }
    val memberMask      = members.reduce(_ | _)
    val completionMasks = requests.map { case (hit, req) =>
      val cbo  = req.fuOpType === LSUOpType.cboInval || req.fuOpType === LSUOpType.cboClean ||
        req.fuOpType === LSUOpType.cboFlush || req.fuOpType === LSUOpType.cboZero
      val mask = Mux(req.isStore && !cbo, 3.U(2.W), 1.U(2.W))
      Mux(
        hit && !req.eliminatedMove && !req.hasException,
        (mask << Cat(req.robUopIdx, 0.U(1.W)))(config.completionBits - 1, 0),
        0.U,
      )
    }
    bank.io.writeAddr := AnsRobPtr.fromUInt(first.robIdx, config).row
    bank.io.writeData.valid := hits.reduce(_ || _)
    val entry = bank.io.writeData.bits
    entry                := Mux(continuing, previous, 0.U.asTypeOf(entry))
    entry.valid          := true.B
    entry.robIdx         := first.robIdx
    entry.instr          := Mux(continuing, previous.instr, first.instr)
    entry.pc             := Mux(continuing, previous.pc, first.pc)
    entry.firstFtqOffset := Mux(continuing, previous.firstFtqOffset, first.ftqOffset)
    entry.nextPc         := last.nextPc
    entry.ftqPtr         := last.ftqPtr
    entry.ftqOffset      := last.commitFtqOffset
    entry.commitType     := first.commitType
    entry.instrSize      := first.instrSize
    entry.received       := Mux(continuing, previous.received, 0.U) | memberMask
    entry.expected       := Mux(continuing, previous.expected, 0.U) | completionMasks.reduce(_ | _)
    entry.realDestSize   := Mux(continuing, previous.realDestSize, 0.U) +
      PopCount(requests.map { case (hit, req) => hit && req.needWriteRf })
    entry.retireCount    := Mux(continuing, previous.retireCount, 0.U) +
      requests.map { case (hit, req) => Mux(hit, req.retireCount, 0.U) }.reduce(_ +& _)
    entry.exceptionBits  := Mux(continuing, previous.exceptionBits, 0.U) |
      requests.map { case (hit, req) => Mux(hit, req.exceptionBits, 0.U) }.reduce(_ | _)
    entry.trapValue      := Mux(continuing, previous.trapValue, first.pc)
    entry.fpWen          := (continuing && previous.fpWen) || requests.map { case (hit, req) => hit && req.fpWen }.reduce(_ || _)
    entry.replayInst     := (continuing && previous.replayInst) ||
      requests.map { case (hit, req) => hit && req.replayInst }.reduce(_ || _)
    entry.flushPipe      := (continuing && previous.flushPipe) ||
      requests.map { case (hit, req) => hit && req.commitSelfFlush }.reduce(_ || _)
    entry.waitForward    := (continuing && previous.waitForward) ||
      requests.map { case (hit, req) => hit && req.waitForward }.reduce(_ || _)
    entry.blockBackward  := (continuing && previous.blockBackward) ||
      requests.map { case (hit, req) => hit && req.blockBackward }.reduce(_ || _)
    entry.interruptSafe  := !first.isMemory && first.fuType =/= FuType.csr.U && first.fuType =/= FuType.fence.U
    entry.isMemory       := first.isMemory
    entry.isWfi          := first.fuType === FuType.csr.U && first.fuOpType === CSROpType.wfi
    when(bank.io.writeData.valid) {
      assert(entry.receivedUops <= entry.instrSize, "too many ROB group members")
      assert(first.instrSize =/= 0.U, "empty ROB group")
      when(continuing) {
        assert(!(previous.received & memberMask).orR, "duplicate ROB enqueue member")
        assert(previous.instrSize === first.instrSize, "continued ROB group size mismatch")
      }
      for ((hit, req) <- requests) {
        when(hit) {
          assert(req.robIdx === first.robIdx, "different ROB entries collided in a bank")
          assert(req.instrSize === first.instrSize, "compressed group size mismatch")
          assert(req.retireCount =/= 0.U, "missing retirement instruction count")
        }
      }
      assert(PopCount(memberMask) === PopCount(hits), "duplicate same-cycle ROB member")
    }
  }

  val bankData = VecInit(banks.map(_.io.readData))
  val ordered  = VecInit(scanPtrs.map(p => bankData(p.bank)))
  commit.io.candidates       := VecInit(ordered.take(config.commitWidth))
  commit.io.blocked          := recovering
  commit.io.mmioBusy         := io.lsq.mmioBusy
  commit.io.interruptPending := io.csr.intrBitSet
  commit.io.hasWaitForward   := banks.map(_.io.hasWaitForward).reduce(_ || _)
  commit.io.wfiEvent         := io.csr.wfiEvent
  commit.io.criticalError    := io.csr.criticalErrorState
  commit.io.trapTarget       := io.csr.trapTarget
  commit.io.oldestException  := exceptionGen.io.out
  exceptionGen.io.redirect   := io.redirectIn
  exceptionGen.io.writeback  := liveWb
  for (lane <- 0 until config.commitWidth) {
    exceptionGen.io.retire(lane).valid := commit.io.commits.commitValid(lane)
    exceptionGen.io.retire(lane).bits  := commit.io.commits.info(lane).robIdx
  }

  io.commits        := commit.io.commits
  io.commits.isWalk := state === walk && !io.redirectIn.valid
  val walkRemaining = (retainedTail.asUInt - walkPtr.asUInt)(config.ptrWidth - 1, 0)
  for (lane <- 0 until config.walkWidth) {
    io.commits.walkValid(lane) := io.commits.isWalk && lane.U < walkRemaining
    io.commits.walkInfo(lane).fromEntry(ordered(lane))
    when(io.commits.walkValid(lane)) {
      assert(ordered(lane).valid && ordered(lane).robIdx === scanPtrs(lane).asUInt, "Walk crossed a missing ROB entry")
    }
  }
  rab.io.demand := PopCount(io.enq.needAlloc)
  rab.io.commitSize      := io.commits.info
    .zip(io.commits.commitValid)
    .map { case (info, valid) => Mux(valid, info.realDestSize, 0.U) }
    .reduce(_ +& _)
  rab.io.redirect        := io.redirectIn.valid
  rab.io.recovering      := recovering
  rab.io.startWalk.valid := state === waitRestore && io.restoreDone && !io.redirectIn.valid
  rab.io.startWalk.bits  := Mux(snapshot.valid, snapshot.bits.rabPtr, rab.io.deqPtr)
  rab.io.walkSize        := io.commits.walkInfo
    .zip(io.commits.walkValid)
    .map { case (info, valid) => Mux(valid, info.realDestSize, 0.U) }
    .reduce(_ +& _)
  rab.io.walkLast        := state === walk && walkRemaining <= config.walkWidth.U
  rab.io.finish          := state === walk && rab.io.walkEnd && !io.redirectIn.valid

  io.redirect           := io.redirectIn
  io.rabCommits         := rab.io.rabCommits
  io.robDeqPtr          := commit.io.deqPtr
  io.flushOut           := commit.io.flush
  io.exception          := commit.io.exception
  io.lsq.lcommit        := PopCount(io.commits.info.zip(io.commits.commitValid).map { case (entry, valid) =>
    valid && (entry.commitType === CommitType.load.U || entry.commitType === CommitType.atomic.U)
  })
  io.lsq.scommit        := PopCount(io.commits.info.zip(io.commits.commitValid).map { case (entry, valid) =>
    valid && (entry.commitType === CommitType.store.U || entry.commitType === CommitType.atomic.U)
  })
  io.lsq.commit         := io.commits.commitValid.asUInt.orR
  io.lsq.pendingPtr     := commit.io.deqPtr
  io.lsq.pendingPtrNext := commit.io.deqPtr + commit.io.deqCount
  io.csr.fflags.valid   := io.commits.info.zip(io.commits.commitValid).map { case (e, v) => v && e.wflags }.reduce(_ || _)
  io.csr.fflags.bits    := io.commits.info
    .zip(io.commits.commitValid)
    .map { case (e, v) => Mux(v && e.wflags, e.fflags, 0.U) }
    .reduce(_ | _)
  io.csr.dirtyFs        := io.commits.info.zip(io.commits.commitValid).map { case (e, v) => v && e.fpWen }.reduce(_ || _)
  io.csr.retiredInstr   := io.commits.info
    .zip(io.commits.commitValid)
    .map { case (e, v) => Mux(v, e.retireCount, 0.U) }
    .reduce(_ +& _)
  io.debug.occupancy    := enqPtr.io.occupancy
  io.debug.enqPtr       := enqPtr.io.enqPtr
  io.debug.head         := ordered.head
  io.debug.rabOccupancy := rab.io.occupancy
  io.debug.rabPending   := rab.io.pending
  io.debug.recovering   := recovering
}
