// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu

import chisel3._
import chisel3.util._

import ansercore.frontend.bpu.tage.TAGEMeta
import ansercore.frontend.bpu.ftb.FTBSlots
import ansercore.frontend.bpu.ittage.ITTAGEMeta
import ansercore.frontend.ftq.{FTQPtr, HasFTQParameters}
import ansercore.frontend.FetchBlockEnd
import ansercore.frontend.CFIAttribute
import ansercore.frontend.FetchBlock
import ansercore.frontend.bpu.ras.RASCheckpoint
import ansercore.frontend.bpu.phr.PHRCheckpoint

/* *** public *** */
// Csr -> BPU
class BPUCtrl extends BPUBundle {
  // predictor enable
  val uftbEnable: Bool   = Bool()
  val abtbEnable: Bool   = Bool()
  val ftbEnable: Bool    = Bool()
  val tageEnable: Bool   = Bool()
  val ittageEnable: Bool = Bool()
  val rasEnable: Bool    = Bool()
}

class BPUMeta extends BPUBundle {
  val ftb    = new FTBSlots
  val tage   = Vec(NumBr, new TAGEMeta)
  val ittage = new ITTAGEMeta
  val phr    = new PHRCheckpoint
  val ras    = new RASCheckpoint
}

class PredictionUpdate extends BPUBundle with HasFTQParameters {
  val ftqPtr            = new FTQPtr
  val end               = new FetchBlockEnd
  val meta              = new BPUMeta
  val overridesPrevious = Bool()
}

class BPURedirectCheckpoint extends BPUBundle {
  val phr = new PHRCheckpoint
  val ras = new RASCheckpoint
}

class BPUTrainMeta extends BPUBundle {
  val ftb    = new FTBSlots
  val tage   = Vec(NumBr, new TAGEMeta)
  val ittage = new ITTAGEMeta
  val phr    = new PHRCheckpoint
}

class BPURedirect extends BPUBundle {
  val fetchBlock = new FetchBlock
  val checkpoint = new BPURedirectCheckpoint
  val action     = BPURedirectAction()
  val restartPC  = UInt(PCWidth.W)
}

object BPURedirectAction extends ChiselEnum {
  val usePC, useRAS, waitForResume = Value
}

// Backend & FTQ -> BPU
class BPUTrain extends BPUBundle {
  val fetchBlock = new FetchBlock
  val mispredict = Bool()
  val meta       = new BPUTrainMeta
}
