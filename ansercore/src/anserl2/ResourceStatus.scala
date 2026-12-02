/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import chisel3._
import chisel3.util._

/** Read-only outstanding-resource observation, not architectural residency. Counts describe occupied slots in each
  * ownership layer; a transaction may occupy several layers during transfer. Stored retired data is not occupancy.
  * Bounds include fixed queues/stages and parameterized contexts/credits.
  */
class ResourceStatus(p: CacheParams, slices: Int = 1) extends Bundle {
  private val bits = Widths.index(slices * (64 + 16 * p.mshrCount + p.wbbReserved) + 1)
  val mshrs        = UInt(bits.W)
  val responses    = UInt(bits.W)
  val writebacks   = UInt(bits.W)
  val requests     = UInt(bits.W)
  val queues       = UInt(bits.W)
  val pipeline     = UInt(bits.W)
  val serializers  = UInt(bits.W)
  val controllers  = UInt(bits.W)
  val retryOwners  = UInt(bits.W)
  val credits      = UInt(bits.W)
  val ready        = Bool()

  def idle: Bool = ready && !Seq(
    mshrs,
    responses,
    writebacks,
    requests,
    queues,
    pipeline,
    serializers,
    controllers,
    retryOwners,
    credits,
  ).map(_.orR).reduce(_ || _)
}

/** Per-cycle replay observations from one slice. */
class ReplayStalls(p: CacheParams) extends Bundle {
  val snapshotReplayDirectoryWait = Bool()
  val victimBlockedRefills        = UInt(Widths.index(p.mshrCount + 1).W)
}
