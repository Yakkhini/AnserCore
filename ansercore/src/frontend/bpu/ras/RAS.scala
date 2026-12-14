// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.ras

import chisel3._
import chisel3.util._
import utils.HasCircularQueuePtrHelper
import ansercore.frontend.RASAction

class RAS extends RASModule with HasCircularQueuePtrHelper {
  class RASIO extends RASBundle {
    val prediction = Output(Valid(UInt(PCWidth.W)))
    val checkpoint = Output(new RASCheckpoint)
    val update     = Flipped(Valid(new RASOperation))
    val recovery   = Flipped(Valid(new RASRecovery))
    val train      = Flipped(Valid(new RASOperation))
  }

  val io                 = IO(new RASIO)
  // alias
  val specValid          = io.update.valid
  val specOperation      = io.update.bits
  val specReturnAddr     = specOperation.returnAddr
  val recoveryValid      = io.recovery.valid
  val recovery           = io.recovery.bits
  val recoveryOperation  = recovery.operation
  val recoveryReturnAddr = recoveryOperation.returnAddr
  val recoveryCheckpoint = recovery.checkpoint
  val commitValid        = io.train.valid
  val commitOperation    = io.train.bits
  val commitReturnAddr   = commitOperation.returnAddr

  //// memory
  val sqTail         = RegInit(0.U.asTypeOf(new SQPtr))
  val sqTOS          = RegInit(0.U.asTypeOf(new SQPtr))
  val sqHead         = RegInit(0.U.asTypeOf(new SQPtr))
  val sqOldestStored = RegInit(0.U.asTypeOf(new SQPtr))
  val sqEntries      = Reg(Vec(SQDepth, new SQEntry))
  val rsTOSW         = RegInit(0.U.asTypeOf(new RSPtr))
  val rsTOSR         = RegInit(0.U.asTypeOf(new RSPtr))
  val rsBOS          = RegInit(0.U.asTypeOf(new RSPtr))
  val rsEntries      = Reg(Vec(RSDepth, new RSEntry))

  val specPushEn       = specValid && specOperation.hasPush
  val specMovesTopEn   = specValid && specOperation.movesTop
  val recoveryPushEn   = recoveryValid && recoveryOperation.hasPush
  val commitPushEn     = commitValid && commitOperation.hasPush
  val commitMovesTopEn = commitValid && commitOperation.movesTop
  // SQ
  val recoverySQTail   = recoveryCheckpoint.sqTail
  when(specPushEn || recoveryPushEn) {
    val sqAllocPtr = Mux(recoveryValid, recoveryCheckpoint.sqTail, sqTail)
    sqEntries(sqAllocPtr.value).nos        := Mux(recoveryValid, recoveryCheckpoint.sqTOS, sqTOS)
    sqEntries(sqAllocPtr.value).returnAddr := Mux(recoveryValid, recoveryReturnAddr, specReturnAddr)
  }

  when(specPushEn || recoveryValid) {
    val nextRecoverySQTail = Mux(recoveryOperation.hasPush, recoverySQTail + 1.U, recoverySQTail)
    sqTail := Mux(recoveryValid, nextRecoverySQTail, sqTail + 1.U)
  }
  when(specMovesTopEn || recoveryValid) {
    val recoverySQTOS     = recoveryCheckpoint.sqTOS
    val recoverySQNOS     = sqEntries(recoverySQTOS.value).nos
    val nextRecoverySQTOS = Mux(
      recoveryOperation.movesTop,
      Mux(recoveryOperation.hasPush, recoverySQTail, recoverySQNOS),
      recoverySQTOS,
    )

    val specSQNOS     = sqEntries(sqTOS.value).nos
    val nextSpecSQTOS = Mux(specOperation.hasPush, sqTail, specSQNOS)
    sqTOS := Mux(recoveryValid, nextRecoverySQTOS, nextSpecSQTOS)
  }

  when(commitPushEn) {
    sqHead := sqHead + 1.U
  }

  // RS
  val rsTOSWOH = rsTOSW.toOH
  val rsPUSHOH = rsTOSWOH.rotateLeft(1)
  val rsEmpty  = isEmpty(rsTOSW, rsBOS)
  val rsFull   = isFull(rsTOSW, rsBOS)
  when(specMovesTopEn || recoveryValid) {
    val recoveryRSTOSR     = recoveryCheckpoint.rsTOSR
    val nextRecoveryRSTOSR = Mux(
      recoveryOperation.movesTop,
      Mux(recoveryOperation.hasPush, recoveryRSTOSR + 1.U, recoveryRSTOSR - 1.U),
      recoveryRSTOSR,
    )
    val nextSpecRSTOSR     = Mux(specOperation.hasPush, rsTOSR + 1.U, rsTOSR - 1.U)
    rsTOSR := Mux(recoveryValid, nextRecoveryRSTOSR, nextSpecRSTOSR)
  }
  when(commitPushEn) {
    for (slot <- rsEntries.indices) {
      when(rsPUSHOH(slot)) {
        rsEntries(slot).returnAddr := commitReturnAddr
      }
    }
  }
  when(commitMovesTopEn) {
    rsTOSW := Mux(commitOperation.hasPush, rsTOSW + 1.U, rsTOSW - 1.U)
    when(rsEmpty && commitOperation.hasPop) {
      rsBOS := rsBOS - 1.U
    }.elsewhen(rsFull && commitOperation.hasPush) {
      rsBOS := rsBOS + 1.U
    }
  }

  // SQ [head, tail), RS (BOS, TOSW]. Compare the full pointers across wrap.
  // [head , tail)
  // val sqTOSInFlight = isNotBefore(sqTOS, sqHead) && isBefore(sqTOS, sqTail)
  // [sqOldestStored, tail)
  val sqTOSInStoredRange      = isNotBefore(sqTOS, sqOldestStored) && isBefore(sqTOS, sqTail)
  // [head, sqOldestStored)
  val sqTOSInOverwrittenRange = isNotBefore(sqTOS, sqHead) && isBefore(sqTOS, sqOldestStored)
  // (BOS, TOSW]
  val rsTOSRInCommittedRange  = isAfter(rsTOSR, rsBOS) && isNotAfter(rsTOSR, rsTOSW)

  val rsTOSRValid = rsTOSRInCommittedRange && !sqTOSInOverwrittenRange
  val sqTOSValid  = sqTOSInStoredRange

  val sqReturnAddr = sqEntries(sqTOS.value).returnAddr
  val rsReturnAddr = rsEntries(rsTOSR.value).returnAddr

  val rasValid      = sqTOSValid || rsTOSRValid
  val rasReturnAddr = Mux(sqTOSValid, sqReturnAddr, rsReturnAddr)
  // output
  val checkpoint    = Wire(new RASCheckpoint)
  checkpoint.rsTOSR := rsTOSR
  checkpoint.sqTOS  := sqTOS
  checkpoint.sqTail := sqTail

  io.prediction.valid := rasValid
  io.prediction.bits  := rasReturnAddr
  io.checkpoint       := checkpoint

  // assert
}
