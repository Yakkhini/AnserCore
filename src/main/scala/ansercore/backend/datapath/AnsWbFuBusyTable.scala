/* 中央写回忙表：把共享同一 PRF 写口的所有 EXU 预约合并。
 *
 * 每个 IQ 已经按自己的 EXU 维护一份写回槽表；这里按物理写口 OR 合并，
 * 回送 IQ 屏蔽跨周期写回冲突；同拍候选冲突由 data0 的 AnsWBCollideChecker 处理。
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

  // ALU lat0 与 MUL/F2I lat2 的跨周期写口冲突；同拍冲突仍由 data0 仲裁。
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

  // FP 三个 FEX 各有独立 FpWB；load 口预留给 LSU，不在这里合并。
}
