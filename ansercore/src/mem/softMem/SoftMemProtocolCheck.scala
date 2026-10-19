// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem.softMem

import ansercore.backend.BackendMemIO
import ansercore.backend.issue.IssueUtils
import chisel3._

private[softMem] object SoftMemProtocolCheck {
  def apply(m: BackendMemIO): Unit = {
    m.loadResult.zipWithIndex.foreach { case (r, i) =>
      val wake   = m.loadWakeup(i)
      var valid  = wake.valid
      var bits   = wake.bits
      for (_ <- 1 to 3) {
        valid = RegNext(valid && !IssueUtils.needFlush(bits.robIdx, m.flush), false.B)
        bits  = RegNext(bits)
      }
      val due    = valid && !IssueUtils.needFlush(bits.robIdx, m.flush)
      val cancel = m.loadCancel(i).second
      assert(!cancel || due, "C3 cancellation without a live prediction")
      when(due) {
        assert(
          cancel || (r.valid && r.bits.intWen && r.bits.robIdx === bits.robIdx &&
            r.bits.robUopIdx === bits.robUopIdx && r.bits.pdest === bits.pdest),
          "missing C3 load result",
        )
      }
      when(r.valid) {
        assert(!cancel && !(r.bits.intWen && r.bits.fpWen), "conflicting load response")
        when(r.bits.exceptionBits.orR || r.bits.replayInst) {
          assert(!r.bits.intWen && !r.bits.fpWen, "fault or replay cannot write the register file")
        }
      }
    }
    val stalled    = m.maintenanceResponse.valid && !m.maintenanceResponse.ready
    val saved      = RegNext(m.maintenanceResponse.bits)
    when(RegNext(stalled, false.B)) {
      assert(
        m.maintenanceResponse.valid && m.maintenanceResponse.bits.asUInt === saved.asUInt,
        "changed maintenance response under backpressure",
      )
    }
    val busy       = RegInit(false.B)
    val savedOwner = Reg(chiselTypeOf(m.nonSpecRequest.bits))
    when(m.nonSpecRequest.fire) {
      assert(!busy, "second irreversible request")
      savedOwner := m.nonSpecRequest.bits
      busy       := true.B
    }
    when(m.nonSpecDone.valid) {
      assert(busy && m.nonSpecDone.bits.asUInt === savedOwner.asUInt, "wrong irreversible response")
      busy := false.B
    }
    when(busy) {
      assert(!IssueUtils.needFlush(savedOwner.robIdx, m.flush), "cannot flush an authorized transaction")
    }
  }
}
