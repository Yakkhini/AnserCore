// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.mainpipe

import chisel3._

object MainPipeSrc {
  def STORE  = 0.U(2.W)
  def ATOMIC = 1.U(2.W)
  def PROBE  = 2.U(2.W)
  def REFILL = 3.U(2.W)
}

// Track completed S3 handshakes to avoid sending the same output twice under backpressure.
private[mainpipe] object S3Channel {
  val Tag             = 0
  val Meta            = 1
  val Data            = 2
  val FirstWriteBack  = 3
  val ProbeResponse   = 4
  val AtomicResponse  = 5
  val StoreHit        = 6
  val SecondWriteBack = 7
  val Count           = SecondWriteBack + 1
}

private[mainpipe] object LRSC {
  val CounterBits     = 6
  val InitialCount    = (1 << CounterBits) - 1
  val ExpiryThreshold = 8
}
