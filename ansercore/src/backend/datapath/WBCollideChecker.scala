// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Same-cycle data0 writeback-port conflict checking. For each shared PRF write port, fixed priority selects the
 * lowest EXU index and blocks other candidates. Cross-cycle reservations belong to WBFUBusyTable.
 */
package ansercore.backend.datapath

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueParams

class WBCollideCheckerIO(
  val nEXU:   Int,
  val nIntWB: Int,
  val nFPWB:  Int,
) extends Bundle {
  val valid  = Input(Vec(nEXU, Bool()))
  val fuType = Input(Vec(nEXU, FUType()))
  val intWen = Input(Vec(nEXU, Bool()))
  val fpWen  = Input(Vec(nEXU, Bool()))

  val intGrant    = Output(Vec(nEXU, Bool()))
  val fpGrant     = Output(Vec(nEXU, Bool()))
  val intConflict = Output(Vec(nEXU, Bool()))
  val fpConflict  = Output(Vec(nEXU, Bool()))
}

class WBCollideChecker(
  val nEXU:   Int = IssueParams.nEXU,
  val nIntWB: Int = IssueParams.nIntWB,
  val nFPWB:  Int = IssueParams.nFPWB,
) extends Module {
  val io = IO(new WBCollideCheckerIO(nEXU, nIntWB, nFPWB))

  io.intGrant.foreach(_ := true.B)
  io.fpGrant.foreach(_ := true.B)
  io.intConflict.foreach(_ := false.B)
  io.fpConflict.foreach(_ := false.B)

  def connectPorts(
    port:     Int,
    members:  Seq[ansercore.backend.issue.EXUParams],
    enable:   Vec[Bool],
    grant:    Vec[Bool],
    conflict: Vec[Bool],
  ): Unit = {
    // Only fixed-latency results participate in data0 conflict checks, including FEX F2I on its integer port.
    // Held DIV/CSR/FENCE/FDIV/load results arbitrate at the actual writeback port.
    val requests    = VecInit(members.map { e =>
      io.valid(e.exuIdx) && enable(e.exuIdx) && e.isFixedFU(io.fuType(e.exuIdx))
    })
    val winnerOH    = PriorityEncoderOH(requests.asUInt)
    val anyConflict = PopCount(requests) > 1.U
    members.zipWithIndex.foreach { case (exu, i) =>
      grant(exu.exuIdx)    := !requests(i) || winnerOH(i)
      conflict(exu.exuIdx) := anyConflict
    }
  }

  for (port <- 0 until nIntWB) {
    DataPathParams.intWBGroups.get(port).foreach { members =>
      connectPorts(port, members, io.intWen, io.intGrant, io.intConflict)
    }
  }
  for (port <- 0 until nFPWB) {
    DataPathParams.fpWBGroups.get(port).foreach { members =>
      connectPorts(port, members, io.fpWen, io.fpGrant, io.fpConflict)
    }
  }
}
