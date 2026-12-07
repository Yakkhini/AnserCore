/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.prefetch

import chisel3._
import chisel3.util.log2Ceil

/** Best-offset prefetch parameters and candidate offsets. Optional student coverage, performance databases, and early
  * prefetch scheduling are outside this bundle.
  */
case class BOPParameters(
  virtualTrain:             Boolean  = true,
  rrTableEntries:           Int      = 256,
  rrTagBits:                Int      = 12,
  scoreBits:                Int      = 5,
  roundMax:                 Int      = 50,
  badScore:                 Int      = 2,
  dQEntries:                Int      = 16,
  dQLatency:                Int      = 300,
  dQMaxLatency:             Int      = 1024,
  offsetList:               Seq[Int] = BOPParameters.offsets,
  issueConfidenceGate:      Boolean  = false,
  issueConfidenceThreshold: Int      = 14,
) {
  require(issueConfidenceThreshold > 0 && issueConfidenceThreshold <= 15)
  require(rrTableEntries >= 2 && (rrTableEntries & (rrTableEntries - 1)) == 0)
  require(rrTagBits > 0 && scoreBits > 0 && scoreBits <= 16 && roundMax > 0)
  require(badScore >= 0 && badScore <= (1 << scoreBits) - 1)
  require(dQEntries >= 2 && (dQEntries & (dQEntries - 1)) == 0)
  require(dQMaxLatency > 1 && dQLatency >= 0 && dQLatency < dQMaxLatency)
  require(offsetList.nonEmpty && offsetList.distinct.size == offsetList.size && !offsetList.contains(0))
  val offsetBits: Int                      = math.max(3, log2Ceil(offsetList.map(math.abs).max + 1) + 1)
  val ptrBits: Int                         = math.max(1, log2Ceil(offsetList.size))
  val roundBits: Int                       = math.max(1, log2Ceil(roundMax + 1))
  val scoreMax: Int                        = (1 << scoreBits) - 1
  def effectiveEntries(addrBits: Int): Int =
    if (addrBits >= 6 + log2Ceil(rrTableEntries) + rrTagBits) rrTableEntries else 2
  def effectiveTagBits(addrBits: Int): Int =
    if (addrBits >= 6 + log2Ceil(rrTableEntries) + rrTagBits) rrTagBits else addrBits - 7
}
object BOPParameters {
  val offsets: Seq[Int] = Seq(
    -256, -250, -243, -240, -225, -216, -200, -192, -180, -162, -160, -150, -144, -135, -128, -125, -120, -108, -100,
    -96, -90, -81, -80, -75, -72, -64, -60, -54, -50, -48, -45, -40, -36, -32, -30, -27, -25, -24, -20, -18, -16, -15,
    -12, -10, -9, -8, -6, -5, -4, -3, -2, -1, 1, 2, 3, 4, 5, 6, 8, 9, 10, 12, 15, 16, 18, 20, 24, 25, 27, 30, 32, 36,
    40, 45, 48, 50, 54, 60, 64, 72, 75, 80, 81, 90, 96, 100, 108, 120, 125, 128, 135, 144, 150, 160, 162, 180, 192, 200,
    216, 225, 240, 243, 250,
  )

  /** Physical-address BOP candidate table. */
  val pbopOffsets: Seq[Int] = Seq(
    -32, -30, -27, -25, -24, -20, -18, -16, -15, -12, -10, -9, -8, -6, -5, -4, -3, -2, -1, 1, 2, 3, 4, 5, 6, 8, 9, 10,
    12, 15, 16, 18, 20, 24, 25, 27, 30,
  )

  /** Virtual-address BOP candidate table; the virtual/TLB path is deferred. */
  val vbopOffsets: Seq[Int] = Seq(-117, -147, -91, 117, 147, 91) ++ offsets
  val pbop: BOPParameters   = BOPParameters(virtualTrain = false, badScore = 1, offsetList = pbopOffsets)
  val vbop: BOPParameters   = BOPParameters(virtualTrain = true, badScore = 2, offsetList = vbopOffsets)
}
class TestOffsetReq(addrBits: Int, params: BOPParameters) extends Bundle {
  val address = UInt(addrBits.W)
  val offset  = SInt(params.offsetBits.W)
  val ptr     = UInt(params.ptrBits.W)
}
class TestOffsetResp(params: BOPParameters) extends Bundle {
  val ptr = UInt(params.ptrBits.W)
  val hit = Bool()
}
