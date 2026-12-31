// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Central writeback busy table. OR per-EXU reservations by shared physical PRF write port, then return masks to
 * IQs to prevent cross-cycle conflicts. WBCollideChecker handles same-cycle candidates in data0.
 */
package ansercore.backend.datapath

import chisel3._

import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueParams

class WBFUBusyTable(val params: BundleParams = BundleParams()) extends Module {
  val nEXU = IssueParams.nEXU

  val io = IO(new Bundle {
    val write = Vec(nEXU, Input(new WBFUBusyTableWriteBundle(IssueParams.wbBusyTableWidth)))
    val read  = Vec(nEXU, Output(new WBFUBusyTableReadBundle(IssueParams.wbBusyTableWidth)))
  })

  for (e <- 0 until nEXU) {
    io.read(e).intWBBusyTable := 0.U
    io.read(e).fpWBBusyTable  := 0.U
  }

  // Cross-cycle conflicts between ALU latency0 and MUL/F2I latency2; data0 still arbitrates same-cycle conflicts.
  val intWBReservePorts: Seq[Int] = Seq(1, 2)

  for (p <- intWBReservePorts) {
    val members = IssueParams.allEXUs.filter(_.intWBPort == p)
    if (members.nonEmpty) {
      val merged = members.map(e => io.write(e.exuIdx).intWBBusyTable).reduce(_ | _)
      members.foreach { e =>
        io.read(e.exuIdx).intWBBusyTable := merged
      }
    }
  }

  // Each of the three FEX units owns a distinct FpWB; load ports are reserved for LSU and excluded here.
}
