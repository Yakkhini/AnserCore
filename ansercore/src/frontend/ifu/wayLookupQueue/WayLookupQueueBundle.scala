// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.wayLookupQueue

import chisel3._
import chisel3.util._

import utils.CircularQueuePtr
import ansercore.frontend.FrontendExcept

class WayLookupPtr(implicit p: WayLookupQueueParameters) extends CircularQueuePtr[WayLookupPtr](p.wayLookupQueueDepth)

class WayLookupTLBInfo extends WayLookupQueueBundle {
  val isNC   = Bool()
  val isMMIO = Bool()
}

class WayLookupPacket extends WayLookupQueueBundle {
  val wayLookupInfo = new WayLookupEntry
  val exceptInfo    = FrontendExcept()
}

class WayLookupExceptionEntry extends WayLookupQueueBundle {
  val ptr    = UInt(WayLookupQueueIdxWidth.W)
  val except = FrontendExcept()

  def valid = FrontendExcept.isException(except)
}

class WayLookupCacheInfo extends WayLookupQueueBundle {
  val vSetIdx = UInt(SetIdxWidth.W)
  val wayMask = UInt(numWays.W)
}

class WayLookupEntry extends WayLookupQueueBundle {
  val itlbInfo  = new WayLookupTLBInfo
  val cacheInfo = new WayLookupCacheInfo
}

class WayLookupProbeIO extends WayLookupQueueBundle {
  val setIdx   = Output(UInt(SetIdxWidth.W))
  val wayOH    = Output(UInt(numWays.W))
  val conflict = Input(Bool())
}
