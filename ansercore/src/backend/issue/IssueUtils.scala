// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Shared issue-domain helpers. */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.rename.RenameRedirect

object IssueUtils {

  /** For a 128-entry ROB with eight-bit robIdx, modular distance below 128 denotes a younger entry without an extra
    * flag.
    */
  def isYounger(robIdx: UInt, redirectRobIdx: UInt): Bool = {
    val diff = robIdx -% redirectRobIdx
    diff =/= 0.U && !diff(diff.getWidth - 1)
  }

  def needFlush(robIdx: UInt, redirect: Valid[RenameRedirect]): Bool = {
    val younger = isYounger(robIdx, redirect.bits.robIdx)
    val itself  = redirect.bits.flushItself && robIdx === redirect.bits.robIdx
    redirect.valid && (younger || itself)
  }

  /** Age dependencies once per elapsed cycle, including cycles waiting in IQ. The two-bit sequence 01 -> 10 -> 00
    * follows time, not first/second cancellation signals. Issue metadata is already aligned to next-cycle data0 and
    * must not shift again when stored in deqDly. Leaving the window ends short-term cancellation tracking, not
    * necessarily PRF writeback.
    */
  def shiftLoadDependency(dep: Vec[UInt]): Vec[UInt] =
    VecInit(dep.map(x => (x << 1)(x.getWidth - 1, 0)))

  /** Dependencies for the cycle after a wakeup: loads establish their own root; other producers propagate existing
    * dependencies.
    */
  def wakeupDependency(dep: Vec[UInt], loadLane: Option[Int]): Vec[UInt] =
    VecInit(dep.zipWithIndex.map { case (bits, lane) =>
      if (loadLane.contains(lane)) 1.U(bits.getWidth.W)
      else (bits << 1)(bits.getWidth - 1, 0)
    })

  def mergeLoadDependency(deps: Seq[Vec[UInt]]): Vec[UInt] = {
    val width = deps.head.length
    VecInit((0 until width).map { i =>
      deps.map(_(i)).reduce(_ | _)
    })
  }

  def isLoadCancelled(deps: Vec[UInt], ldCancel: Vec[LoadCancel]): Bool =
    LoadShouldCancel(deps, ldCancel)

  // Same modular order as isYounger for equal-width ROB indices. Compare the
  // low bits in parallel with generation equality on late scheduler paths.
  private def youngerByIndex(robIdx: UInt, redirectRobIdx: UInt): Bool = {
    val flag = robIdx.getWidth - 1
    val a    = robIdx(flag - 1, 0)
    val b    = redirectRobIdx(flag - 1, 0)
    // Equality across opposite generations is exactly half a ring away.
    Mux(robIdx(flag) === redirectRobIdx(flag), a > b, a < b)
  }

  def flushByIndex(robIdx: UInt, redirect: Valid[RenameRedirect]): Bool = {
    val younger = youngerByIndex(robIdx, redirect.bits.robIdx)
    val itself  = redirect.bits.flushItself && robIdx === redirect.bits.robIdx
    redirect.valid && (younger || itself)
  }
}
