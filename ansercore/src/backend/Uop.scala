// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend

import chisel3._
import chisel3.util.log2Ceil

/** Per-entry capacities, independent of pipeline bandwidth. Defaults cover the scalar backend. */
final case class UopParams(
  maxUopsPerEntry:       Int = 4,
  maxWbPerEntry:         Int = 4,
  maxArchDestsPerEntry:  Int = 4,
  maxArchInstrsPerEntry: Int = 8,
) {
  require(Seq(maxUopsPerEntry, maxWbPerEntry, maxArchDestsPerEntry, maxArchInstrsPerEntry).forall(_ > 0))
  private def width(size:       Int): Int = math.max(1, log2Ceil(size))
  val uopIndexWidth: Int                  = width(maxUopsPerEntry)
  val uopCountWidth: Int                  = width(maxUopsPerEntry + 1)
  val completionIndexWidth: Int           = width(maxWbPerEntry)
  val wbCountWidth: Int                   = width(maxWbPerEntry + 1)
  val archDestCountWidth: Int             = width(maxArchDestsPerEntry + 1)
  val retireCountWidth: Int               = width(maxArchInstrsPerEntry + 1)
  def retiredWidth(commitWidth: Int): Int = width(commitWidth * maxArchInstrsPerEntry + 1)
}

/** Immutable description repeated on every member; ROB records it once, on first admission. */
class RobGroupInfo(val shape: UopParams) extends Bundle {
  val numUops     = UInt(shape.uopCountWidth.W)
  val numWB       = UInt(shape.wbCountWidth.W)
  val retireCount = UInt(shape.retireCountWidth.W)
}
