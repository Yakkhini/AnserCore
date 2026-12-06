package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

/** ROB unit fixture: deterministic one-cycle PC responder, independent of the FTQ lifecycle tests. The fixture's
  * pcResponse input optionally supplies a successor override at query capture.
  */
class AnsRobTestHarness(val params: BundleParams = BundleParams(), writebackPorts: Int = 1) extends Module {
  val io  = IO(new AnsRobIO(params, AnsRobParams.from(params, writebackPorts)))
  val rob = Module(new AnsRob(params, writebackPorts))
  io <> rob.io
  val q    = rob.io.pcQuery
  val pc   = 0x1000.U + (q.bits.ftqOffset << 1)
  val next = Mux(io.pcResponse.valid, io.pcResponse.bits, pc + Mux(q.bits.isRvc, 2.U, 4.U))
  rob.io.pcResponse.valid := RegNext(q.valid, false.B)
  rob.io.pcResponse.bits  := RegEnable(Mux(q.bits.successor, next, pc), q.valid)
}
