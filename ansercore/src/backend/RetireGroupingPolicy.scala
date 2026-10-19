// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend

import chisel3._
import ansercore.backend.Bundles._

/** Only reviewed, non-trapping scalar operations may share an architectural retirement group. Unknown/new functional
  * units are deliberately excluded. A one-instruction group may still contain any supported number of micro-operations
  * and completion tasks.
  */
object RetireGroupingPolicy {
  def safe(fu: UInt, hasException: Bool, waitForward: Bool, blockBackward: Bool, flush: Bool): Bool = {
    val reviewed = fu === FuType.alu.U || fu === FuType.mul.U || fu === FuType.div.U ||
      fu === FuType.bku.U || fu === FuType.fmac.U || fu === FuType.falu.U ||
      fu === FuType.fdiv.U || fu === FuType.fcvt.U
    reviewed && !hasException && !waitForward && !blockBackward && !flush
  }
  def safe(inst: DecodedInst): Bool                                                                 =
    safe(inst.fuType, inst.hasException, inst.waitForward, inst.blockBackward, inst.commitSelfFlush)
  def safe(inst: DynInst): Bool                                                                     =
    safe(inst.fuType, inst.hasException, inst.waitForward, inst.blockBackward, inst.commitSelfFlush)
  def adjacent(a: DecodedInst, b: DecodedInst): Bool                                                =
    a.ftqPtr === b.ftqPtr && !a.isLastInFtqEntry &&
      (a.commitFtqOffset +& Mux(b.instr(1, 0) =/= 3.U, 1.U, 2.U)) === b.ftqOffset
}
