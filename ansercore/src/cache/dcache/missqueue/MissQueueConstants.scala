// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.missqueue

import anserl2.compactchi.CompactCHIOpcode

object MissQueueConst {
  val nClients    = 8
  // Retrying every cycle when all four ways are valid would monopolize MainPipe's refill port.
  // Wait 16 cycles so a snoop to the same set has time to invalidate a way.
  val victimRetry = 16
}

object CMOOpcode {
  def CLEAN = CompactCHIOpcode.Req.CleanShared
  def FLUSH = CompactCHIOpcode.Req.CleanInvalid
  def INVAL = CompactCHIOpcode.Req.MakeInvalid
}
