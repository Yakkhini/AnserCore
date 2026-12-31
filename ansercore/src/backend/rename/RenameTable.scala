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
      (if (isInteger) IntReadPorts else FPReadPorts) * params.renameWidth,
      new RATReadPort(tableWidth, params.physicalRegWidth),
    )
  val specWritePorts = Vec(RABCommitWidth, Input(new RATWritePort(tableWidth, params.physicalRegWidth)))
  val archWritePorts = Vec(RABCommitWidth, Input(new RATWritePort(tableWidth, params.physicalRegWidth)))
  val oldPdest       = Vec(RABCommitWidth, Output(UInt(params.physicalRegWidth.W)))
  val needFree       = Vec(RABCommitWidth, Output(Bool()))
  val snpt           = Input(new SnapshotPort(params))
  val debugRdata     = Vec(32, Output(UInt(params.physicalRegWidth.W)))
  val debugSpecRdata = Vec(32, Output(UInt(params.physicalRegWidth.W)))

  val snapshotFull     = Output(Bool())
  val snapshotValids   = Output(Vec(RenameSnapshotNum, Bool()))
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
  val oldPdest      = RegInit(VecInit(Seq.fill(RABCommitWidth)(0.U(params.physicalRegWidth.W))))
  val needFree      = RegInit(VecInit(Seq.fill(RABCommitWidth)(false.B)))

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
    needFree := VecInit(Seq.fill(RABCommitWidth)(false.B))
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
  val intAddrWidth = log2Ceil(IntLogicRegs)
  val fpAddrWidth  = log2Ceil(FPLogicRegs)

  val redirect       = Input(Bool())
  val cancelRecovery = Input(Bool())
  val installed      = Output(Bool())
  val restoreDone    = Output(Bool())
  val commitSafeNext = Output(Bool())
  val replaySafeNext = Output(Bool())
  val replayIdle     = Output(Bool())
  val rabCommits     = Input(new RABCommitIO(params))
  val snpt           = Input(new SnapshotPort(params))

  val intReadPorts   =
    Vec(
      params.renameWidth,
      Vec(RenameParams.IntReadPorts, new RATReadPort(intAddrWidth, params.physicalRegWidth)),
    )
  val fpReadPorts    =
    Vec(params.renameWidth, Vec(RenameParams.FPReadPorts, new RATReadPort(fpAddrWidth, params.physicalRegWidth)))
  val intRenamePorts =
    Vec(params.renameWidth, Input(new RATWritePort(intAddrWidth, params.physicalRegWidth)))
  val fpRenamePorts  =
    Vec(params.renameWidth, Input(new RATWritePort(fpAddrWidth, params.physicalRegWidth)))

  val intOldPdest  = Vec(RABCommitWidth, Output(UInt(params.physicalRegWidth.W)))
  val fpOldPdest   = Vec(RABCommitWidth, Output(UInt(params.physicalRegWidth.W)))
  val intNeedFree  = Vec(RABCommitWidth, Output(Bool()))
  val debugIntRAT  = Vec(IntLogicRegs, Output(UInt(params.physicalRegWidth.W)))
  val debugFPRAT   = Vec(FPLogicRegs, Output(UInt(params.physicalRegWidth.W)))
  val debugIntSpec = Vec(IntLogicRegs, Output(UInt(params.physicalRegWidth.W)))
  val debugFPSpec  = Vec(FPLogicRegs, Output(UInt(params.physicalRegWidth.W)))
}

/** Wrap both RATs, read ports and commit/walk write ports. */
class RenameTableManager(val params: BundleParams = BundleParams()) extends Module {
  require(
    params.renameWidth == RABCommitWidth,
    "walk and rename write ports must share the same speculative write-port group",
  )

  val io = IO(new RenameTableManagerIO(params))

  val intRAT = Module(new RenameTable(isInteger = true, params))
  val fpRAT  = Module(new RenameTable(isInteger = false, params))

  for (rat <- Seq(intRAT, fpRAT)) {
    rat.io.redirect       := io.redirect
    rat.io.cancelRecovery := io.cancelRecovery
    rat.io.snpt           := io.snpt
  }
  io.installed   := intRAT.io.installed && fpRAT.io.installed
  io.restoreDone := intRAT.io.restoreDone && fpRAT.io.restoreDone
  // Every retired RAB mapping writes either the integer or the FP RAT.
  // Only the extra integer reference check needs a register after that beat.
  // The RAB commit strobe denotes a nonempty prefix. No lane-count
  // comparison belongs on the path back to the recovery controller.
  val sending     = io.rabCommits.isCommit
  assert(!sending || io.rabCommits.commitValid.head, "RAB commit must start at lane zero")
  val checkingInt = RegNext(intRAT.io.archWritePorts.map(_.wen).reduce(_ || _), false.B)
  io.commitSafeNext := !sending && !checkingInt
  assert(
    io.commitSafeNext === (intRAT.io.commitSafeNext && fpRAT.io.commitSafeNext),
    "RAB retirement must identify the pending RAT writes",
  )
  io.replaySafeNext := intRAT.io.replaySafeNext && fpRAT.io.replaySafeNext
  // The free lists also block a walk with no valid lanes. Check the
  // shared walk strobe directly, without re-encoding the lane count.
  io.replayIdle     := intRAT.io.replayIdle && fpRAT.io.replayIdle && !io.rabCommits.isWalk
  assert(intRAT.io.restoreDone === fpRAT.io.restoreDone, "integer and floating restores lost synchronization")

  intRAT.io.readPorts.zip(io.intReadPorts.flatten).foreach { case (ratPort, port) =>
    ratPort.hold := port.hold
    ratPort.addr := port.addr
    port.data    := ratPort.data
  }
  fpRAT.io.readPorts.zip(io.fpReadPorts.flatten).foreach { case (ratPort, port) =>
    ratPort.hold := port.hold
    ratPort.addr := port.addr
    port.data    := ratPort.data
  }

  for (i <- 0 until RABCommitWidth) {
    val info        = io.rabCommits.info(i)
    val commitValid = io.rabCommits.commitValid(i)
    val walkValid   = io.rabCommits.walkValid(i)

    // Update architectural mappings at commit.
    intRAT.io.archWritePorts(i).wen  := io.rabCommits.isCommit && commitValid && info.rfWen
    intRAT.io.archWritePorts(i).addr := info.ldest
    intRAT.io.archWritePorts(i).data := info.pdest
    fpRAT.io.archWritePorts(i).wen   := io.rabCommits.isCommit && commitValid && info.fpWen
    fpRAT.io.archWritePorts(i).addr  := info.ldest
    fpRAT.io.archWritePorts(i).data  := info.pdest

    // Replay and ordinary rename own disjoint beats.
    intRAT.io.specWritePorts(i).wen  := io.rabCommits.isWalk && walkValid && info.rfWen
    intRAT.io.specWritePorts(i).addr := info.ldest
    intRAT.io.specWritePorts(i).data := info.pdest
    fpRAT.io.specWritePorts(i).wen   := io.rabCommits.isWalk && walkValid && info.fpWen
    fpRAT.io.specWritePorts(i).addr  := info.ldest
    fpRAT.io.specWritePorts(i).data  := info.pdest
  }

  for ((spec, rename) <- intRAT.io.specWritePorts.zip(io.intRenamePorts)) {
    // Select the address and data in parallel with normal admission.
    when(!io.rabCommits.isWalk) {
      spec.wen  := rename.wen
      spec.addr := rename.addr
      spec.data := rename.data
    }
  }
  for ((spec, rename) <- fpRAT.io.specWritePorts.zip(io.fpRenamePorts)) {
    // Select the address and data in parallel with normal admission.
    when(!io.rabCommits.isWalk) {
      spec.wen  := rename.wen
      spec.addr := rename.addr
      spec.data := rename.data
    }
  }

  io.intOldPdest  := intRAT.io.oldPdest
  io.fpOldPdest   := fpRAT.io.oldPdest
  io.intNeedFree  := intRAT.io.needFree
  io.debugIntRAT  := intRAT.io.debugRdata
  io.debugFPRAT   := fpRAT.io.debugRdata
  io.debugIntSpec := intRAT.io.debugSpecRdata
  io.debugFPSpec  := fpRAT.io.debugSpecRdata

  assert(intRAT.io.snapshotFull === fpRAT.io.snapshotFull, "integer/floating RAT snapshot fullness differs")
  assert(intRAT.io.snapshotValids === fpRAT.io.snapshotValids, "integer/floating RAT snapshot valids differ")
  assert(intRAT.io.snapshotEnqIndex === fpRAT.io.snapshotEnqIndex, "integer/floating RAT snapshot indices differ")
}
