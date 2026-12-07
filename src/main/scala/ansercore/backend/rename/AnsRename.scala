/* Rename top level (design sections 3/4/5): physical allocation, RAT updates, source mapping, same-cycle bypass,
 * move elimination, ROB index allocation, snapshots and walk recovery. Unlike Kunminghu, uses only integer/FP
 * registers and excludes vector/SSIT/WaitTable state. Ascending lane-order foldLeft gives the latest writer
 * priority. Excludes performance counters, difftest and trace, while retaining stallReason; see rename-ds.md.
 */
package ansercore.backend.rename

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles
import ansercore.backend.Bundles.{BundleParams, DecodedInst, DynInst, FuType, LSUOpType, SrcType}
import AnsRenameParams._
import ansercore.backend.AnsSnapshotCreate
import ansercore.backend.rob.{AnsRobParams, AnsRobPtr}

class AnsRenameIO(val params: BundleParams = BundleParams()) extends Bundle {
  val intAddrWidth = log2Ceil(intLogicRegs)
  val fpAddrWidth  = log2Ceil(fpLogicRegs)

  val recovering      = Input(Bool())
  val restore         = Input(Bool())
  val restoreDone     = Output(Bool())
  val walkApplied     = Output(Bool())
  val snapshotCreated = Output(Valid(new AnsSnapshotCreate(params, AnsRobParams.from(params))))

  val redirect     = Input(Valid(new AnsRenameRedirect(params)))
  val rabCommits   = Input(new AnsRabCommitIO(params))
  val snpt         = Input(new AnsSnapshotPort(params))
  val lastSnapshot = Input(Valid(new AnsSnapshotCreate(params, AnsRobParams.from(params))))
  val snptIsFull   = Input(Bool())

  val in         = Vec(params.renameWidth, Flipped(Decoupled(new DecodedInst(params))))
  val fusionInfo = Vec(params.renameWidth - 1, Input(new AnsFusionInfo))
  val out        = Vec(params.renameWidth, Decoupled(new DynInst(params)))

  val intReadPorts =
    Vec(
      params.renameWidth,
      Vec(AnsRenameParams.intReadPorts, Input(new AnsRatReadRequest(intAddrWidth))),
    )
  val fpReadPorts  =
    Vec(params.renameWidth, Vec(AnsRenameParams.fpReadPorts, Input(new AnsRatReadRequest(fpAddrWidth))))

  val stallReason = Output(new AnsRenameStallReason)

  val debugIntRat       = Vec(intLogicRegs, Output(UInt(params.physicalRegWidth.W)))
  val debugFpRat        = Vec(fpLogicRegs, Output(UInt(params.physicalRegWidth.W)))
  val debugIntSpec      = Vec(intLogicRegs, Output(UInt(params.physicalRegWidth.W)))
  val debugFpSpec       = Vec(fpLogicRegs, Output(UInt(params.physicalRegWidth.W)))
  val debugIntFreeCount = Output(UInt(log2Ceil(intFreeListSize + 1).W))
  val debugFpFreeCount  = Output(UInt(log2Ceil(fpFreeListSize + 1).W))
}

class AnsRename(val params: BundleParams = BundleParams()) extends Module {
  val width    = params.renameWidth
  require(params.uop.maxUopsPerEntry >= params.renameWidth)
  require(params.uop.maxWbPerEntry >= params.renameWidth && params.uop.maxWbPerEntry >= 2)
  require(params.uop.maxArchDestsPerEntry >= params.renameWidth)
  val numSrc   = params.numSrc
  val phyWidth = params.physicalRegWidth
  val robWidth = params.robIndexWidth

  val io = IO(new AnsRenameIO(params))
  // ROB holds recovery through drain/restore/walk; only its restore pulse resets RAT/FreeLists.
  io.restoreDone := RegNext(RegNext(RegNext(io.restore, false.B), false.B), false.B)
  val walkWrite = io.rabCommits.isWalk && io.rabCommits.walkValid.asUInt.orR
  io.walkApplied := !walkWrite && !RegNext(walkWrite, false.B) &&
    !RegNext(RegNext(walkWrite, false.B), false.B)

  val compressUnit = Module(new AnsCompressUnit(params))
  val intFreeList  = Module(new AnsMEFreeList(params))
  val fpFreeList   = Module(new AnsStdFreeList(params))
  val ratManager   = Module(new AnsRenameTableManager(params))

  // Output DynInst buffer shared by snapshot generation and final output.
  val uops = Wire(Vec(width, new DynInst(params)))

  val dispatchCanAccept = io.out.head.ready
  val freeListsReady    = intFreeList.io.canAllocate && fpFreeList.io.canAllocate
  val canOut            = dispatchCanAccept && freeListsReady && !io.recovering && !io.redirect.valid

  intFreeList.io.doAllocate := (dispatchCanAccept && !io.recovering && !io.redirect.valid) || io.rabCommits.isWalk
  fpFreeList.io.doAllocate  := (dispatchCanAccept && !io.recovering && !io.redirect.valid) || io.rabCommits.isWalk

  for (freeList <- Seq(intFreeList, fpFreeList)) {
    freeList.io.redirect := io.restore
    freeList.io.walk     := io.rabCommits.isWalk
    freeList.io.commit   := io.rabCommits
  }

  // Early RAT requests use addresses driven before T1; read data stays inside Rename.
  // AnsRatReadRequest matches Backend's RAT request shape for direct connection.
  for (i <- 0 until width) {
    for (j <- 0 until AnsRenameParams.intReadPorts) {
      ratManager.io.intReadPorts(i)(j).hold := io.intReadPorts(i)(j).hold
      ratManager.io.intReadPorts(i)(j).addr := io.intReadPorts(i)(j).addr
    }
    for (j <- 0 until AnsRenameParams.fpReadPorts) {
      ratManager.io.fpReadPorts(i)(j).hold := io.fpReadPorts(i)(j).hold
      ratManager.io.fpReadPorts(i)(j).addr := io.fpReadPorts(i)(j).addr
    }
  }
  ratManager.io.redirect   := io.restore
  ratManager.io.rabCommits := io.rabCommits

  // ROB compression.
  compressUnit.io.in.zip(io.in).foreach { case (sink, source) =>
    sink.valid := source.valid
    sink.bits  := source.bits
  }
  val needRobFlags = compressUnit.io.out.needRobFlags
  val instrSizes   = compressUnit.io.out.instrSizes

  // Count instructions that actually require a new ROB entry this cycle.
  def needRob(lane: Int): Bool = io.in(lane).valid && needRobFlags(lane)
  val robOffset                = (0 until width).map(lane => PopCount((0 until lane).map(needRob(_))))
  val validCount               = PopCount((0 until width).map(needRob(_)))

  // Rename allocates robIdx one cycle ahead of ROB so snapshots can record CFI identities.
  val robIdxHead          = RegInit(0.U(robWidth.W))
  val lastCycleMispredict = RegNext(io.redirect.valid && !io.redirect.bits.flushItself, false.B)
  val robIdxHeadNext      = Mux(
    io.redirect.valid,
    io.redirect.bits.robIdx,
    Mux(lastCycleMispredict, robIdxHead +% 1.U, Mux(canOut, robIdxHead +% validCount, robIdxHead)),
  )
  robIdxHead := robIdxHeadNext

  // Per-lane destination-register classification.
  val hasException = Wire(Vec(width, Bool()))
  val isMove       = Wire(Vec(width, Bool()))
  val needIntDest  = Wire(Vec(width, Bool()))
  val needFpDest   = Wire(Vec(width, Bool()))
  for (i <- 0 until width) {
    hasException(i) := io.in(i).bits.hasException
    // Eliminate moves only when exception-free.
    isMove(i)       := io.in(i).valid && io.in(i).bits.isMove && !hasException(i)
    needIntDest(i)  := io.in(i).valid && io.in(i).bits.intWen
    needFpDest(i)   := io.in(i).valid && io.in(i).bits.fpWen
  }

  // Allocation and walk requests.
  val walkNeedIntDest = Wire(Vec(width, Bool()))
  val walkNeedFpDest  = Wire(Vec(width, Bool()))
  val walkIsMove      = Wire(Vec(width, Bool()))
  for (i <- 0 until width) {
    walkNeedIntDest(i) := io.rabCommits.walkValid(i) && io.rabCommits.info(i).rfWen
    walkNeedFpDest(i)  := io.rabCommits.walkValid(i) && io.rabCommits.info(i).fpWen
    walkIsMove(i)      := io.rabCommits.info(i).isMove

    intFreeList.io.allocateReq(i) := needIntDest(i) && !isMove(i)
    intFreeList.io.walkReq(i)     := walkNeedIntDest(i) && !walkIsMove(i)
    fpFreeList.io.allocateReq(i)  := needFpDest(i)
    fpFreeList.io.walkReq(i)      := walkNeedFpDest(i)
  }

  val allocatedDest = Wire(Vec(width, UInt(phyWidth.W)))
  for (i <- 0 until width) {
    allocatedDest(i) := MuxCase(
      0.U(phyWidth.W),
      Seq(needIntDest(i) -> intFreeList.io.allocatePhyReg(i), needFpDest(i) -> fpFreeList.io.allocatePhyReg(i)),
    )
  }

  // Source mapping through RAT reads.
  val psrcRaw = Wire(Vec(width, Vec(numSrc, UInt(phyWidth.W))))
  for (i <- 0 until width) {
    val srcType = io.in(i).bits.srcType
    val slot0   = Mux1H(
      Seq(
        SrcType.isInteger(srcType(0))  -> ratManager.io.intReadPorts(i)(0).data,
        SrcType.isFloating(srcType(0)) -> ratManager.io.fpReadPorts(i)(0).data,
      )
    )
    val slot1   = Mux1H(
      Seq(
        SrcType.isInteger(srcType(1))  -> ratManager.io.intReadPorts(i)(1).data,
        SrcType.isFloating(srcType(1)) -> ratManager.io.fpReadPorts(i)(1).data,
      )
    )
    psrcRaw(i) := VecInit(slot0, slot1, ratManager.io.fpReadPorts(i)(2).data)

    // Macro fusion reuses the next lane's already-read port for source 2, or selects x0.
    if (i < width - 1) {
      when(io.fusionInfo(i).rs2FromRs2)(psrcRaw(i)(1) := ratManager.io.intReadPorts(i + 1)(1).data)
        .elsewhen(io.fusionInfo(i).rs2FromRs1)(psrcRaw(i)(1) := ratManager.io.intReadPorts(i + 1)(0).data)
        .elsewhen(io.fusionInfo(i).rs2FromZero)(psrcRaw(i)(1) := 0.U)
    }
  }

  // Same-cycle bypass and pdest.
  // For each source in lane i, check earlier lanes k<i for a matching logical register and write domain.
  // Ascending foldLeft places later writers in outer muxes, giving the nearest writer priority as in Kunminghu.
  val psrc  = Wire(Vec(width, Vec(numSrc, UInt(phyWidth.W))))
  val pdest = Wire(Vec(width, UInt(phyWidth.W)))
  psrc(0)  := psrcRaw(0)
  pdest(0) := Mux(isMove(0), psrc(0)(0), allocatedDest(0))
  for (i <- 1 until width) {
    val srcType = io.in(i).bits.srcType
    for (j <- 0 until numSrc) {
      val bypass = (0 until i).foldLeft(psrcRaw(i)(j)) { (acc, k) =>
        val writeType  = MuxLookup(srcType(j), false.B)(
          Seq(SrcType.integer.U -> needIntDest(k), SrcType.floating.U -> needFpDest(k))
        )
        val dependency = (io.in(k).bits.logicalDest === io.in(i).bits.logicalSrc(j)) && writeType
        Mux(dependency, pdest(k), acc)
      }
      psrc(i)(j) := bypass
    }
    pdest(i) := Mux(isMove(i), psrc(i)(0), allocatedDest(i))
  }

  // Determine output valid independently of snapshots for genSnapshot.
  for (i <- 0 until width) {
    io.out(i).valid := io.in(i).valid && freeListsReady && !io.recovering && !io.redirect.valid
  }

  // Snapshot generation.
  // Generate for a new group when sufficiently spaced from the last snapshot, with capacity and no generation last cycle.
  val snapshot    = Wire(Vec(width, Bool()))
  val genSnapshot = (0 until width).map(i => io.out(i).fire && snapshot(i)).reduce(_ || _)
  io.snapshotCreated.valid       := genSnapshot
  io.snapshotCreated.bits.slot   := intFreeList.io.snapshotEnqIndex
  io.snapshotCreated.bits.robPtr := AnsRobPtr.fromUInt(robIdxHead, AnsRobParams.from(params))
  val lastCycleCreateSnpt = RegNext(genSnapshot && !io.snptIsFull, false.B)
  val sameSnptDistance    = (rabCommitWidth * 4).U
  val notInSameSnpt       = RegNext(
    !io.lastSnapshot.valid || ((robIdxHeadNext - io.lastSnapshot.bits.robPtr.toUInt) >= sameSnptDistance),
    false.B,
  )
  // Require snapshot capacity so ROB cannot record a snapshot that was never enqueued.
  val allowSnpt           = notInSameSnpt && !lastCycleCreateSnpt && !io.snptIsFull

  // Assemble output DynInst.
  for (i <- 0 until width) {
    uops(i)        := 0.U.asTypeOf(new DynInst(params))
    Bundles.connectSamePort(uops(i), io.in(i).bits)
    uops(i).psrc   := psrc(i)
    uops(i).pdest  := pdest(i)
    uops(i).robIdx := robIdxHead +% robOffset(i)
    val groupMembers = (0 until width).map(k => io.in(k).valid && compressUnit.io.out.masks(i)(k))
    val wbCount      = groupMembers.zipWithIndex
      .map { case (member, k) =>
        Mux(member, AnsScalarCompletion.count(io.in(k).bits, isMove(k)), 0.U)
      }
      .reduce(_ +& _)
    val archCount    = groupMembers
      .zip(io.in)
      .map { case (member, in) =>
        Mux(member, in.bits.retireCount, 0.U)
      }
      .reduce(_ +& _)
    uops(i).group.numUops := instrSizes(i)
    uops(i).group.numWB       := wbCount
    uops(i).group.retireCount := archCount
    when(io.out(i).fire) {
      assert(wbCount <= params.uop.maxWbPerEntry.U, "scalar group exceeds completion capacity")
      assert(archCount <= params.uop.maxArchInstrsPerEntry.U, "scalar group exceeds retirement capacity")
    }
    uops(i).robUopIdx         := PopCount((0 until i).map(k => io.in(k).valid && robOffset(k) === robOffset(i)))
    uops(i).snapshotFirst     := genSnapshot && !VecInit(io.in.take(i).map(_.valid) :+ false.B).asUInt.orR
    uops(i).snapshotSlot      := intFreeList.io.snapshotEnqIndex
    uops(i).eliminatedMove    := isMove(i)
    snapshot(i)               := allowSnpt && FuType.isControlFlow(io.in(i).bits.fuType) && io.in(i).fire
  }

  // FreeList snapshots headPtr in T0; RAT snapshots spec_table one cycle later, as in Kunminghu.
  val freeListSnpt = Wire(new AnsSnapshotPort(params))
  freeListSnpt         := io.snpt
  freeListSnpt.snptEnq := genSnapshot
  intFreeList.io.snpt  := freeListSnpt
  fpFreeList.io.snpt   := freeListSnpt

  val tableSnpt = Wire(new AnsSnapshotPort(params))
  tableSnpt          := io.snpt
  tableSnpt.snptEnq  := genSnapshot
  ratManager.io.snpt := tableSnpt

  // Speculative RAT writes during rename.
  for (i <- 0 until width) {
    ratManager.io.intRenamePorts(i).wen  :=
      needIntDest(
        i
      ) && intFreeList.io.canAllocate && intFreeList.io.doAllocate && !io.recovering && !io.redirect.valid
    ratManager.io.intRenamePorts(i).addr := io.in(i).bits.logicalDest
    ratManager.io.intRenamePorts(i).data := pdest(i)

    ratManager.io.fpRenamePorts(i).wen  :=
      needFpDest(
        i
      ) && fpFreeList.io.canAllocate && fpFreeList.io.doAllocate && !io.recovering && !io.redirect.valid
    ratManager.io.fpRenamePorts(i).addr := io.in(i).bits.logicalDest
    ratManager.io.fpRenamePorts(i).data := allocatedDest(i)
  }

  // FreeList reclamation of old physical registers at commit.
  for (i <- 0 until rabCommitWidth) {
    intFreeList.io.freeReq(i)    := ratManager.io.intNeedFree(i)
    intFreeList.io.freePhyReg(i) := RegNext(ratManager.io.intOldPdest(i))

    val fpCommit = io.rabCommits.isCommit && io.rabCommits.commitValid(i) && io.rabCommits.info(i).fpWen
    fpFreeList.io.freeReq(i)    := RegNext(fpCommit, false.B)
    fpFreeList.io.freePhyReg(i) := ratManager.io.fpOldPdest(i)
  }

  // Output handshake.
  for (i <- 0 until width) {
    io.in(i).ready := !io.in(0).valid || canOut
    io.out(i).bits := uops(i)
  }

  // Stall reasons (design section 4.2.1).
  val anyInputValid = VecInit(io.in.map(_.valid)).asUInt.orR
  io.stallReason.integerFreeList  := anyInputValid && !intFreeList.io.canAllocate
  io.stallReason.floatingFreeList := anyInputValid && !fpFreeList.io.canAllocate
  io.stallReason.walk             := io.recovering
  io.stallReason.redirect         := io.redirect.valid
  io.stallReason.downstream       :=
    anyInputValid && freeListsReady && !io.recovering && !io.redirect.valid && !dispatchCanAccept

  io.debugIntRat       := ratManager.io.debugIntRat
  io.debugFpRat        := ratManager.io.debugFpRat
  io.debugIntSpec      := ratManager.io.debugIntSpec
  io.debugFpSpec       := ratManager.io.debugFpSpec
  io.debugIntFreeCount := intFreeList.io.debugFreeCount
  io.debugFpFreeCount  := fpFreeList.io.debugFreeCount

  // Protocol assertions following Kunminghu and rename-codex.
  for (i <- 0 until width) {
    when(io.in(i).valid) {
      assert(!(io.in(i).bits.intWen && io.in(i).bits.fpWen), "one scalar uop cannot write both register files")
      when(io.in(i).bits.intWen) {
        assert(io.in(i).bits.logicalDest =/= 0.U, "integer destination must not be x0")
      }
    }
  }
  assert(!(io.rabCommits.isCommit && io.rabCommits.isWalk), "commit and walk are mutually exclusive")
  when(io.rabCommits.isWalk) {
    for (i <- 0 until width) {
      assert(!ratManager.io.intRenamePorts(i).wen, "normal integer rename overlapped walk")
      assert(!ratManager.io.fpRenamePorts(i).wen, "normal floating rename overlapped walk")
    }
  }
  assert(intFreeList.io.snapshotFull === fpFreeList.io.snapshotFull, "free-list snapshots lost synchronization")
  assert(intFreeList.io.snapshotValids === fpFreeList.io.snapshotValids, "free-list snapshot valids differ")
  assert(
    intFreeList.io.snapshotEnqIndex === fpFreeList.io.snapshotEnqIndex,
    "free-list snapshot indices differ",
  )
}

/** Scalar compatibility policy. ROB consumes counts and never decodes these operation kinds. */
private[rename] object AnsScalarCompletion {
  def count(inst: DecodedInst, eliminated: Bool): UInt = {
    val cbo        = Seq(LSUOpType.cboInval, LSUOpType.cboClean, LSUOpType.cboFlush, LSUOpType.cboZero)
      .map(inst.fuOpType === _)
      .reduce(_ || _)
    val splitStore = FuType.isStore(inst.fuType) && !cbo
    Mux(eliminated || inst.hasException, 0.U, Mux(splitStore, 2.U, 1.U))
  }
}
