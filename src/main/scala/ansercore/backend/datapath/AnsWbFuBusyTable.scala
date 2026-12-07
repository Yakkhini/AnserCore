/* Central writeback busy table. OR per-EXU reservations by shared physical PRF write port, then return masks to
 * IQs to prevent cross-cycle conflicts. AnsWBCollideChecker handles same-cycle candidates in data0.
 */
package ansercore.backend.datapath

import chisel3._

import ansercore.backend.Bundles._
import ansercore.backend.issue.AnsIssueParams

class AnsWbFuBusyTable(val params: BundleParams = BundleParams()) extends Module {
  val nExu = AnsIssueParams.nExu

  val io = IO(new Bundle {
    val write = Vec(nExu, Input(new WbFuBusyTableWriteBundle(AnsIssueParams.wbBusyTableWidth)))
    val read  = Vec(nExu, Output(new WbFuBusyTableReadBundle(AnsIssueParams.wbBusyTableWidth)))
  })

  for (e <- 0 until nExu) {
    io.read(e).intWbBusyTable := 0.U
    io.read(e).fpWbBusyTable  := 0.U
  }

  // Cross-cycle conflicts between ALU latency0 and MUL/F2I latency2; data0 still arbitrates same-cycle conflicts.
  val intWbReservePorts: Seq[Int] = Seq(1, 2)

  for (p <- intWbReservePorts) {
    val members = AnsIssueParams.allExus.filter(_.intWbPort == p)
    if (members.nonEmpty) {
      val merged = members.map(e => io.write(e.exuIdx).intWbBusyTable).reduce(_ | _)
      members.foreach { e =>
        io.read(e.exuIdx).intWbBusyTable := merged
      }
    }
  }

  // Each of the three FEX units owns a distinct FpWB; load ports are reserved for LSU and excluded here.
}
