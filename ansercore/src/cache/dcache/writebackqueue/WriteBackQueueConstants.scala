// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.writebackqueue

import chisel3._

// Define internal opcodes here so MainPipe and WriteBackQueue agree on the WriteBackReq encoding.
// TXEVT encodes Evict as 0 and WriteBackFull as 1. Internal PassDirty requests use WriteBackFull on the wire.
object WbOpcode {
  val Evict          = 0.U(3.W)
  val WriteEvictFull = 1.U(3.W)
  val WriteBackFull  = 2.U(3.W)
  val SnpResp        = 3.U(3.W)
  val SnpRespData    = 4.U(3.W)
  // Track separately, but send WriteBackFull with response SC_PD.
  val PassDirty      = 5.U(3.W)
}

object WbState {
  val invalid  = 0.U(2.W)
  val req      = 1.U(2.W)
  val waitComp = 2.U(2.W)
  val dat      = 3.U(2.W)
}

object WbChiResp {
  val I     = 0.U(3.W)
  val SC    = 1.U(3.W)
  val UC    = 2.U(3.W)
  val I_PD  = 4.U(3.W)
  val SC_PD = 5.U(3.W)
  val UC_PD = 6.U(3.W)
}
