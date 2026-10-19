// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Central writeback busy table. OR per-EXU reservations by shared physical PRF write port, then return masks to
 * IQs to prevent cross-cycle conflicts. WBCollideChecker handles same-cycle candidates in data0.
 */
package ansercore.backend.datapath

import chisel3._

import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueParams

class WbFuBusyTable(val params: BundleParams = BundleParams()) extends Module {
  val nExu = IssueParams.nExu

  val io = IO(new Bundle {
    val write = Vec(nExu, Input(new WbFuBusyTableWriteBundle(IssueParams.wbBusyTableWidth)))
    val read  = Vec(nExu, Output(new WbFuBusyTableReadBundle(IssueParams.wbBusyTableWidth)))
  })

  for (e <- 0 until nExu) {
    io.read(e).intWbBusyTable := 0.U
    io.read(e).fpWbBusyTable  := 0.U
  }

  // Cross-cycle conflicts between ALU latency0 and MUL/F2I latency2; data0 still arbitrates same-cycle conflicts.
  val intWbReservePorts: Seq[Int] = Seq(1, 2)

  for (p <- intWbReservePorts) {
    val members = IssueParams.allExus.filter(_.intWbPort == p)
    if (members.nonEmpty) {
      val merged = members.map(e => io.write(e.exuIdx).intWbBusyTable).reduce(_ | _)
      members.foreach { e =>
        io.read(e.exuIdx).intWbBusyTable := merged
      }
    }
  }

  // Each of the three FEX units owns a distinct FpWB; load ports are reserved for LSU and excluded here.
}
