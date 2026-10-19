// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Same-cycle data0 writeback-port conflict checking. For each shared PRF write port, fixed priority selects the
 * lowest EXU index and blocks other candidates. Cross-cycle reservations belong to WbFuBusyTable.
 */
package ansercore.backend.datapath

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueParams

class WBCollideCheckerIO(
  val nExu:   Int,
  val nIntWb: Int,
  val nFpWb:  Int,
) extends Bundle {
  val valid  = Input(Vec(nExu, Bool()))
  val fuType = Input(Vec(nExu, FuType()))
  val intWen = Input(Vec(nExu, Bool()))
  val fpWen  = Input(Vec(nExu, Bool()))

  val intGrant    = Output(Vec(nExu, Bool()))
  val fpGrant     = Output(Vec(nExu, Bool()))
  val intConflict = Output(Vec(nExu, Bool()))
  val fpConflict  = Output(Vec(nExu, Bool()))
}

class WBCollideChecker(
  val nExu:   Int = IssueParams.nExu,
  val nIntWb: Int = IssueParams.nIntWb,
  val nFpWb:  Int = IssueParams.nFpWb,
) extends Module {
  val io = IO(new WBCollideCheckerIO(nExu, nIntWb, nFpWb))

  io.intGrant.foreach(_ := true.B)
  io.fpGrant.foreach(_ := true.B)
  io.intConflict.foreach(_ := false.B)
  io.fpConflict.foreach(_ := false.B)

  def connectPorts(
    port:     Int,
    members:  Seq[ansercore.backend.issue.ExuParams],
    enable:   Vec[Bool],
    grant:    Vec[Bool],
    conflict: Vec[Bool],
  ): Unit = {
    // Only fixed-latency results participate in data0 conflict checks, including FEX F2I on its integer port.
    // Held DIV/CSR/FENCE/FDIV/load results arbitrate at the actual writeback port.
    val requests    = VecInit(members.map { e =>
      io.valid(e.exuIdx) && enable(e.exuIdx) && e.isFixedFu(io.fuType(e.exuIdx))
    })
    val winnerOH    = PriorityEncoderOH(requests.asUInt)
    val anyConflict = PopCount(requests) > 1.U
    members.zipWithIndex.foreach { case (exu, i) =>
      grant(exu.exuIdx)    := !requests(i) || winnerOH(i)
      conflict(exu.exuIdx) := anyConflict
    }
  }

  for (port <- 0 until nIntWb) {
    DataPathParams.intWbGroups.get(port).foreach { members =>
      connectPorts(port, members, io.intWen, io.intGrant, io.intConflict)
    }
  }
  for (port <- 0 until nFpWb) {
    DataPathParams.fpWbGroups.get(port).foreach { members =>
      connectPorts(port, members, io.fpWen, io.fpGrant, io.fpConflict)
    }
  }
}
