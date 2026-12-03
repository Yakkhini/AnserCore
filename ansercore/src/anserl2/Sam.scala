/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import chisel3._
import chisel3.util._

/** One System Address Map row: addresses with `(addr & ~mask) == base` go to `nodeId`. Same form as a single-range
  * CoupledL2 `AddressSet`.
  */
final case class SamEntry(base: BigInt, mask: BigInt, nodeId: Int) {
  require(base >= 0 && mask >= 0 && (base & mask) == 0, "SAM base must be aligned to its mask")
  require(nodeId >= 0, "SAM node ID must be non-negative")
}

/** Address-table target selection for downstream TXREQ, as CoupledL2 `SAM.lookup`. The first matching row wins; an
  * address that matches no row uses `default`, so an empty table keeps the single `homeNodeId` behavior.
  */
object Sam {
  def check(table: Seq[SamEntry], addrBits: Int, nodeIdBits: Int): Unit = table.foreach { e =>
    require(
      e.base < (BigInt(1) << addrBits) && e.mask < (BigInt(1) << addrBits),
      s"SAM row $e exceeds the $addrBits-bit address",
    )
    require(e.nodeId < (1 << nodeIdBits), s"SAM node ID ${e.nodeId} exceeds $nodeIdBits bits")
  }

  def lookup(table: Seq[SamEntry], addr: UInt, default: UInt): UInt = {
    val width = default.getWidth
    val hits  = table.map(e => (addr & (~e.mask.U(addr.getWidth.W)).asUInt) === e.base.U)
    PriorityMux(hits :+ true.B, table.map(_.nodeId.U(width.W)) :+ default)
  }
}
