// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Register alias tables. RenameTable and RenameTableManager correspond to Kunminghu RenameTable/Wrapper.
 * Retains integer/FP tables without vector, difftest or debug bypass. T0/T1 timing prioritizes redirect
 * snapshot/architectural restore over walk/rename writes over hold; reads prioritize write-data bypass over a
 * lookup using the registered address.
 */
package ansercore.backend.rename

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles.BundleParams
import RenameParams._

class RenameTableIO(val params: BundleParams, val isInteger: Boolean) extends Bundle {
  val tableWidth = log2Ceil(32)

  val redirect       = Input(Bool())
  val cancelRecovery = Input(Bool())
  val installed      = Output(Bool())
  val restoreDone    = Output(Bool())
  val commitSafeNext = Output(Bool())
  val replaySafeNext = Output(Bool())
  val replayIdle     = Output(Bool())
  val readPorts      =
    Vec(
      (if (isInteger) intReadPorts else fpReadPorts) * params.renameWidth,
      new RatReadPort(tableWidth, params.physicalRegWidth),
    )
  val specWritePorts = Vec(rabCommitWidth, Input(new RatWritePort(tableWidth, params.physicalRegWidth)))
  val archWritePorts = Vec(rabCommitWidth, Input(new RatWritePort(tableWidth, params.physicalRegWidth)))
  val oldPdest       = Vec(rabCommitWidth, Output(UInt(params.physicalRegWidth.W)))
  val needFree       = Vec(rabCommitWidth, Output(Bool()))
  val snpt           = Input(new SnapshotPort(params))
  val debugRdata     = Vec(32, Output(UInt(params.physicalRegWidth.W)))
  val debugSpecRdata = Vec(32, Output(UInt(params.physicalRegWidth.W)))

  val snapshotFull     = Output(Bool())
  val snapshotValids   = Output(Vec(renameSnapshotNum, Bool()))
  val snapshotEnqIndex = Output(UInt(snapshotSelectWidth.W))
}

class RenameTable(val isInteger: Boolean, val params: BundleParams = BundleParams()) extends Module {
  val logicRegs  = 32
  val tableWidth = log2Ceil(logicRegs)

  val io = IO(new RenameTableIO(params, isInteger))

  // Initial speculative/architectural mappings: all integer registers map to p0; FP uses identity mapping.
  val initTable =
    if (isInteger) VecInit.fill(logicRegs)(0.U(params.physicalRegWidth.W))
    else VecInit.tabulate(logicRegs)(i => i.U(params.physicalRegWidth.W))

  val specTable     = RegInit(initTable)
  val specTableNext = WireInit(specTable)
  val archTable     = RegInit(initTable)
  val archTableNext = WireDefault(archTable)
  val oldPdest      = RegInit(VecInit(Seq.fill(rabCommitWidth)(0.U(params.physicalRegWidth.W))))
  val needFree      = RegInit(VecInit(Seq.fill(rabCommitWidth)(false.B)))

  // T0 specWritePorts take effect as t1WSpec in T1; reads register their address in T0 and access the table in T1.
  // Bypass T0 write data into the T1 read result.
  val t1Redirect = RegNext(io.redirect && !io.cancelRecovery, false.B)
  val t1Raddr    = io.readPorts.map(port => RegEnable(port.addr, !port.hold))
  val t1Rdata    = VecInit(t1Raddr.map(specTable(_)))
  val clearSpec  = io.redirect || io.cancelRecovery
  val t1WSpec    = RegNext(Mux(clearSpec, 0.U.asTypeOf(io.specWritePorts), io.specWritePorts))
  val t1Snpt     = RegNext(io.snpt, 0.U.asTypeOf(io.snpt))
  val t2Snpt     = RegNext(t1Snpt, 0.U.asTypeOf(io.snpt))
  val t2Redirect = RegNext(t1Redirect && !io.cancelRecovery, false.B) && !io.cancelRecovery
  io.installed   := RegNext(t2Redirect, false.B)
  io.restoreDone := io.installed && !io.cancelRecovery

  // An integer commit needs one more reference check before its old register can be returned.
  // The free list accepts returns unconditionally on the same edge as the restore request.
  val committing = io.archWritePorts.map(_.wen).reduce(_ || _)
  io.commitSafeNext := !committing && (if (isInteger) !RegNext(committing, false.B) else true.B)
  // A pending T1 write retires on this edge. No later write may be entering the pipe.
  io.replaySafeNext := !clearSpec && !t1Redirect && !t2Redirect && !io.specWritePorts.map(_.wen).reduce(_ || _)
  // The manager checks the RAB write side separately. Ordinary Rename is
  // already excluded while ROB is completing recovery.
  io.replayIdle     := !t1Redirect && !t2Redirect

  val snapshotGen = Module(new SnapshotGenerator(specTable))
  snapshotGen.io.enq      := t1Snpt.snptEnq
  snapshotGen.io.enqData  := specTable
  snapshotGen.io.deq      := t1Snpt.snptDeq
  snapshotGen.io.redirect := t1Redirect
  snapshotGen.io.flushVec := t1Snpt.flushVec
  val snapshots = snapshotGen.io.snapshots

  io.snapshotFull     := snapshotGen.io.full
  io.snapshotValids   := snapshotGen.io.valids
  io.snapshotEnqIndex := snapshotGen.io.enqIndex

  // Redirect replaces the entire speculative table from a snapshot/architectural state; otherwise apply writes with latest-writer priority.
  val t1WSpecOH = t1WSpec.map(w => Mux(w.wen, UIntToOH(w.addr), 0.U))
  for ((next, entry) <- specTableNext.zipWithIndex) {
    val matchVec = t1WSpecOH.map(_.apply(entry))
    // bypass youngest write for same physical register
    val wMatch   = PriorityMux(matchVec.reverse, t1WSpec.map(_.data).reverse)
    next := Mux(
      t2Redirect,
      Mux(t2Snpt.useSnpt, snapshots(t2Snpt.snptSelect)(entry), archTable(entry)),
      Mux(VecInit(matchVec).asUInt.orR, wMatch, specTable(entry)),
    )
  }
  when(!io.cancelRecovery)(specTable := specTableNext)

  // Read ports prioritize write bypass over stored table contents.
  for ((port, i) <- io.readPorts.zipWithIndex) {
    // Hold and the address choose the match. The corresponding T1 write
    // enable already includes the redirect mask and need not gate T0.
    val matches    = io.specWritePorts.map { w =>
      Mux(port.hold, w.addr === t1Raddr(i), w.addr === port.addr)
    }
    val t1Bypass   = VecInit(RegNext(VecInit(matches)).zip(t1WSpec).map { case (hit, w) => hit && w.wen })
    // bypass youngest write for same physical register
    val bypassData = PriorityMux(t1Bypass.reverse, t1WSpec.map(_.data).reverse)
    port.data := Mux(t1Bypass.asUInt.orR, bypassData, t1Rdata(i))
  }

  // Architectural writes and old physical-register tracking for FreeList reclamation.
  for ((w, i) <- io.archWritePorts.zipWithIndex) {
    when(w.wen)(archTableNext(w.addr) := w.data)
    val archMask = VecInit(Seq.fill(params.physicalRegWidth)(w.wen)).asUInt
    oldPdest(i) := MuxCase(
      archTable(w.addr) & archMask,
      io.archWritePorts.take(i).reverse.map(x => (x.wen && x.addr === w.addr, x.data & archMask)),
    )
  }
  archTable := archTableNext

  // need_free applies only to integer RAT: move elimination can share one physical register across logical registers.
  // Scan the whole architectural table before reclaiming an old physical register to ensure no mapping still references it.
  if (isInteger) {
    for (((old, free), i) <- oldPdest.zip(needFree).zipWithIndex) {
      val blockedByDuplicate = if (i == 0) false.B else VecInit(oldPdest.take(i).map(_ === old)).asUInt.orR
      free := VecInit(archTable.map(_ =/= old)).asUInt.andR && !blockedByDuplicate
    }
  } else {
    needFree := VecInit(Seq.fill(rabCommitWidth)(false.B))
  }

  io.oldPdest       := oldPdest
  io.needFree       := needFree
  io.debugRdata     := archTable
  io.debugSpecRdata := specTable

  if (isInteger) {
    for (w <- io.specWritePorts) {
      when(w.wen)(assert(w.addr =/= 0.U, "integer speculative RAT write must not target x0"))
    }
    for (w <- io.archWritePorts) {
      when(w.wen)(assert(w.addr =/= 0.U, "integer architectural RAT write must not target x0"))
    }
  }
  when(t2Redirect && t2Snpt.useSnpt) {
    assert(snapshotGen.io.valids(t2Snpt.snptSelect), "RAT restore selected an invalid snapshot")
  }
}

class RenameTableManagerIO(val params: BundleParams) extends Bundle {
  val intAddrWidth = log2Ceil(intLogicRegs)
  val fpAddrWidth  = log2Ceil(fpLogicRegs)

  val redirect       = Input(Bool())
  val cancelRecovery = Input(Bool())
  val installed      = Output(Bool())
  val restoreDone    = Output(Bool())
  val commitSafeNext = Output(Bool())
  val replaySafeNext = Output(Bool())
  val replayIdle     = Output(Bool())
  val rabCommits     = Input(new RabCommitIO(params))
  val snpt           = Input(new SnapshotPort(params))

  val intReadPorts   =
    Vec(
      params.renameWidth,
      Vec(RenameParams.intReadPorts, new RatReadPort(intAddrWidth, params.physicalRegWidth)),
    )
  val fpReadPorts    =
    Vec(params.renameWidth, Vec(RenameParams.fpReadPorts, new RatReadPort(fpAddrWidth, params.physicalRegWidth)))
  val intRenamePorts =
    Vec(params.renameWidth, Input(new RatWritePort(intAddrWidth, params.physicalRegWidth)))
  val fpRenamePorts  =
    Vec(params.renameWidth, Input(new RatWritePort(fpAddrWidth, params.physicalRegWidth)))

  val intOldPdest  = Vec(rabCommitWidth, Output(UInt(params.physicalRegWidth.W)))
  val fpOldPdest   = Vec(rabCommitWidth, Output(UInt(params.physicalRegWidth.W)))
  val intNeedFree  = Vec(rabCommitWidth, Output(Bool()))
  val debugIntRat  = Vec(intLogicRegs, Output(UInt(params.physicalRegWidth.W)))
  val debugFpRat   = Vec(fpLogicRegs, Output(UInt(params.physicalRegWidth.W)))
  val debugIntSpec = Vec(intLogicRegs, Output(UInt(params.physicalRegWidth.W)))
  val debugFpSpec  = Vec(fpLogicRegs, Output(UInt(params.physicalRegWidth.W)))
}

/** Wrap both RATs, read ports and commit/walk write ports. */
class RenameTableManager(val params: BundleParams = BundleParams()) extends Module {
  require(
    params.renameWidth == rabCommitWidth,
    "walk and rename write ports must share the same speculative write-port group",
  )

  val io = IO(new RenameTableManagerIO(params))

  val intRat = Module(new RenameTable(isInteger = true, params))
  val fpRat  = Module(new RenameTable(isInteger = false, params))

  for (rat <- Seq(intRat, fpRat)) {
    rat.io.redirect       := io.redirect
    rat.io.cancelRecovery := io.cancelRecovery
    rat.io.snpt           := io.snpt
  }
  io.installed   := intRat.io.installed && fpRat.io.installed
  io.restoreDone := intRat.io.restoreDone && fpRat.io.restoreDone
  // Every retired RAB mapping writes either the integer or the FP RAT.
  // Only the extra integer reference check needs a register after that beat.
  // The RAB commit strobe denotes a nonempty prefix. No lane-count
  // comparison belongs on the path back to the recovery controller.
  val sending     = io.rabCommits.isCommit
  assert(!sending || io.rabCommits.commitValid.head, "RAB commit must start at lane zero")
  val checkingInt = RegNext(intRat.io.archWritePorts.map(_.wen).reduce(_ || _), false.B)
  io.commitSafeNext := !sending && !checkingInt
  assert(
    io.commitSafeNext === (intRat.io.commitSafeNext && fpRat.io.commitSafeNext),
    "RAB retirement must identify the pending RAT writes",
  )
  io.replaySafeNext := intRat.io.replaySafeNext && fpRat.io.replaySafeNext
  // The free lists also block a walk with no valid lanes. Check the
  // shared walk strobe directly, without re-encoding the lane count.
  io.replayIdle     := intRat.io.replayIdle && fpRat.io.replayIdle && !io.rabCommits.isWalk
  assert(intRat.io.restoreDone === fpRat.io.restoreDone, "integer and floating restores lost synchronization")

  intRat.io.readPorts.zip(io.intReadPorts.flatten).foreach { case (ratPort, port) =>
    ratPort.hold := port.hold
    ratPort.addr := port.addr
    port.data    := ratPort.data
  }
  fpRat.io.readPorts.zip(io.fpReadPorts.flatten).foreach { case (ratPort, port) =>
    ratPort.hold := port.hold
    ratPort.addr := port.addr
    port.data    := ratPort.data
  }

  for (i <- 0 until rabCommitWidth) {
    val info        = io.rabCommits.info(i)
    val commitValid = io.rabCommits.commitValid(i)
    val walkValid   = io.rabCommits.walkValid(i)

    // Update architectural mappings at commit.
    intRat.io.archWritePorts(i).wen  := io.rabCommits.isCommit && commitValid && info.rfWen
    intRat.io.archWritePorts(i).addr := info.ldest
    intRat.io.archWritePorts(i).data := info.pdest
    fpRat.io.archWritePorts(i).wen   := io.rabCommits.isCommit && commitValid && info.fpWen
    fpRat.io.archWritePorts(i).addr  := info.ldest
    fpRat.io.archWritePorts(i).data  := info.pdest

    // Replay and ordinary rename own disjoint beats.
    intRat.io.specWritePorts(i).wen  := io.rabCommits.isWalk && walkValid && info.rfWen
    intRat.io.specWritePorts(i).addr := info.ldest
    intRat.io.specWritePorts(i).data := info.pdest
    fpRat.io.specWritePorts(i).wen   := io.rabCommits.isWalk && walkValid && info.fpWen
    fpRat.io.specWritePorts(i).addr  := info.ldest
    fpRat.io.specWritePorts(i).data  := info.pdest
  }

  for ((spec, rename) <- intRat.io.specWritePorts.zip(io.intRenamePorts)) {
    // Select the address and data in parallel with normal admission.
    when(!io.rabCommits.isWalk) {
      spec.wen  := rename.wen
      spec.addr := rename.addr
      spec.data := rename.data
    }
  }
  for ((spec, rename) <- fpRat.io.specWritePorts.zip(io.fpRenamePorts)) {
    // Select the address and data in parallel with normal admission.
    when(!io.rabCommits.isWalk) {
      spec.wen  := rename.wen
      spec.addr := rename.addr
      spec.data := rename.data
    }
  }

  io.intOldPdest  := intRat.io.oldPdest
  io.fpOldPdest   := fpRat.io.oldPdest
  io.intNeedFree  := intRat.io.needFree
  io.debugIntRat  := intRat.io.debugRdata
  io.debugFpRat   := fpRat.io.debugRdata
  io.debugIntSpec := intRat.io.debugSpecRdata
  io.debugFpSpec  := fpRat.io.debugSpecRdata

  assert(intRat.io.snapshotFull === fpRat.io.snapshotFull, "integer/floating RAT snapshot fullness differs")
  assert(intRat.io.snapshotValids === fpRat.io.snapshotValids, "integer/floating RAT snapshot valids differ")
  assert(intRat.io.snapshotEnqIndex === fpRat.io.snapshotEnqIndex, "integer/floating RAT snapshot indices differ")
}
