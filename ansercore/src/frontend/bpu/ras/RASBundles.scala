// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.ras

import chisel3._
import chisel3.util._
import utils.CircularQueuePtr
import ansercore.frontend.RASAction
import ansercore.frontend.FetchBlock

class SQPtr(implicit ras: RASParameters) extends CircularQueuePtr[SQPtr](ras.sqDepth)
class RSPtr(implicit ras: RASParameters) extends CircularQueuePtr[RSPtr](ras.rsDepth)

class RSEntry extends RASBundle {
  val returnAddr = UInt(PCWidth.W)
}

class SQEntry extends RASBundle {
  val returnAddr = UInt(PCWidth.W)
  val nos        = new SQPtr
}

class RASCheckpoint extends RASBundle {
  val sqTail = new SQPtr
  val sqTOS  = new SQPtr
  val rsTOSR = new RSPtr
}

class RASOperation extends RASBundle {
  val action     = RASAction()
  val returnAddr = UInt(PCWidth.W)

  def hasPush: Bool  = RASAction.hasPush(action)
  def hasPop: Bool   = RASAction.hasPop(action)
  def movesTop: Bool = hasPush ^ hasPop
}

class RASRecovery extends RASBundle {
  val checkpoint = new RASCheckpoint
  val operation  = new RASOperation
}

object RASOperation {
  def apply(fetchBlock: FetchBlock): RASOperation = {
    val operation = Wire(new RASOperation)
    operation.action     := fetchBlock.end.cfiAttribute.rasAction
    operation.returnAddr := fetchBlock.fallThroughPC
    operation
  }
}

object RASRecovery {
  def apply(fetchBlock: FetchBlock, checkpoint: RASCheckpoint): RASRecovery = {
    val recovery = Wire(new RASRecovery)
    recovery.checkpoint := checkpoint
    recovery.operation  := RASOperation(fetchBlock)
    recovery
  }
}
