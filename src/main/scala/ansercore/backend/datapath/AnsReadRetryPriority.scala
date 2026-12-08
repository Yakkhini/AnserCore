package ansercore.backend.datapath

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._
import ansercore.backend.issue.AnsIssueUtils
import ansercore.backend.rename.AnsRenameRedirect

/** One retry priority shared by every read port. Counts belong to a dynamic uop, not a source grant. */
class AnsReadRetryPriority(val params: BundleParams, nExu: Int) extends Module {
  val io       = IO(new Bundle {
    val request    = Input(
      Vec(
        nExu,
        Valid(new Bundle {
          val robIdx    = UInt(params.robIndexWidth.W)
          val robUopIdx = UInt(params.uop.uopIndexWidth.W)
        }),
      )
    )
    val readFailed = Input(Vec(nExu, Bool()))
    val accepted   = Input(Vec(nExu, Bool()))
    val flush      = Input(Valid(new AnsRenameRedirect(params)))
    val boostExuOH = Output(UInt(nExu.W))
  })
  // Each EXU remembers only its most recently retried uop.
  val owners   = Reg(Vec(nExu, chiselTypeOf(io.request.head.bits)))
  val tracked  = RegInit(VecInit(Seq.fill(nExu)(false.B)))
  val failures = RegInit(VecInit(Seq.fill(nExu)(0.U(3.W))))
  val next     = RegInit(0.U(math.max(1, log2Ceil(nExu)).W))
  val eligible = Wire(Vec(nExu, Bool()))
  for (e <- 0 until nExu) {
    val req            = io.request(e)
    val same           = tracked(e) && req.bits.asUInt === owners(e).asUInt
    val killed         = tracked(e) && AnsIssueUtils.needFlush(owners(e).robIdx, io.flush)
    val incomingKilled = req.valid && AnsIssueUtils.needFlush(req.bits.robIdx, io.flush)
    eligible(e) := req.valid && same && failures(e).andR && !killed && !incomingKilled
    when(killed || incomingKilled || io.accepted(e)) {
      tracked(e)  := false.B
      failures(e) := 0.U
    }.elsewhen(req.valid) {
      owners(e)  := req.bits
      tracked(e) := true.B
      when(!same) {
        failures(e) := io.readFailed(e).asUInt
      }.elsewhen(io.readFailed(e) && !failures(e).andR) {
        failures(e) := failures(e) + 1.U
      }
    }
  }
  val fromNext = VecInit((0 until nExu).map(e => eligible(e) && e.U >= next)).asUInt
  val chosen   = PriorityEncoderOH(Mux(fromNext.orR, fromNext, eligible.asUInt))
  io.boostExuOH := chosen
  when(chosen.orR) {
    val index = OHToUInt(chosen)
    next := Mux(index === (nExu - 1).U, 0.U, index + 1.U)
  }
  assert(PopCount(chosen) <= 1.U, "multiple boosted read requests")
}
