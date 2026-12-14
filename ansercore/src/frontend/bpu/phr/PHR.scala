// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.phr

import chisel3._
import chisel3.util._

class PHR extends PHRModule with PHRHelper {
  class PHRIO extends PHRBundle {
    val update              = Flipped(Valid(new PHRPath))
    val recover             = Flipped(Valid(new PHRRecovery))
    val checkpoint          = Output(new PHRCheckpoint)
    val predictionFoldedPHR = Output(new PHRAllFoldedHistories)
    val trainCheckpoint     = Input(new PHRCheckpoint)
    val trainFoldedPHR      = Output(new PHRAllFoldedHistories)
  }

  val io = IO(new PHRIO)

  val nextWritePtr     = RegInit(0.U.asTypeOf(new PHRPtr(RingChunks)))
  val phrRing          = RegInit(0.U.asTypeOf(Vec(RingChunks, UInt(Shamt.W))))
  val currentFoldedPHR = RegInit(0.U.asTypeOf(new PHRAllFoldedHistories))

  // The caller saves the state before this update with the fetch block.
  val currentLogicalPHR = readLogical(phrRing, nextWritePtr)
  val currentCheckpoint = captureCheckpoint(currentLogicalPHR, nextWritePtr)
  io.checkpoint := currentCheckpoint

  val recovery         = io.recover.bits
  val updateHash       = io.update.bits.hash
  val recoveryHash     = recovery.path.hash
  val restoredHistory  = readLogicalAtCheckpoint(phrRing, recovery.checkpoint)
  val recoveredHistory =
    Mux(recovery.taken, ((restoredHistory << Shamt) ^ recoveryHash)(MaxHistoryBits - 1, 0), restoredHistory)
  val nextFoldedPHR    = MuxCase(
    currentFoldedPHR,
    Seq(
      io.recover.valid -> currentFoldedPHR.foldFromPHR(recoveredHistory),
      io.update.valid  -> currentFoldedPHR.updateFolded(currentLogicalPHR, updateHash),
    ),
  )

  // An update appends a taken path. Recovery takes priority and appends only if the recovered block was taken.
  when(io.recover.valid || io.update.valid) {
    val base    = Mux(io.recover.valid, recovery.checkpoint, currentCheckpoint)
    val advance = !io.recover.valid || recovery.taken
    val hash    = Mux(io.recover.valid, recoveryHash, updateHash)
    phrRing      := restoreOrAdvance(phrRing, base, advance, hash)
    nextWritePtr := Mux(advance, base.nextWritePtr + 1.U, base.nextWritePtr)
  }
  currentFoldedPHR := nextFoldedPHR

  // New predictions use the history after this cycle's update or recovery.
  io.predictionFoldedPHR := nextFoldedPHR
  io.trainFoldedPHR      := currentFoldedPHR.foldFromPHR(readLogicalAtCheckpoint(phrRing, io.trainCheckpoint))
}
