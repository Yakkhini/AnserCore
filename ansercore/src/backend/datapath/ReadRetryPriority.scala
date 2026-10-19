// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.datapath

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueUtils
import ansercore.backend.rename.RenameRedirect

/** One retry priority shared by every read port. Counts belong to a dynamic uop, not a source grant. */
class ReadRetryPriority(val params: BundleParams, nExu: Int, filtered: Boolean = false) extends Module {
  val io        = IO(new Bundle {
    val sameOwner  = Option.when(filtered)(Input(Vec(nExu, Bool())))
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
    val flush      = Input(Valid(new RenameRedirect(params)))
    val boostExuOH = Output(UInt(nExu.W))
  })
  // Each EXU remembers only its most recently retried uop.
  val owners    = Reg(Vec(nExu, chiselTypeOf(io.request.head.bits)))
  val tracked   = RegInit(VecInit(Seq.fill(nExu)(false.B)))
  val failures  = RegInit(VecInit(Seq.fill(nExu)(0.U(3.W))))
  val suffix    = RegInit(Fill(nExu, true.B))
  val eligible  = Wire(Vec(nExu, Bool()))
  for (e <- 0 until nExu) {
    val req            = io.request(e)
    val compare        = req.bits.asUInt === owners(e).asUInt
    val same           = tracked(e) && io.sameOwner.map(_(e)).getOrElse(compare)
    when(tracked(e) && req.valid) {
      assert(same === compare, "retry identity changed across issue")
    }
    val killed         = tracked(e) && IssueUtils.flushByIndex(owners(e).robIdx, io.flush)
    val incomingKilled = req.valid && IssueUtils.flushByIndex(req.bits.robIdx, io.flush)
    // A matching owner and request have the same age. In the integrated
    // path the IQ has already removed every killed request from Data0.
    if (filtered) assert(!incomingKilled, "redirected request reached read arbitration")
    // Clearing an owner also resets its counter. The threshold bit can
    // therefore be captured in parallel with the counter, off the grant path.
    val saturated      = RegInit(false.B)
    assert(saturated === (tracked(e) && failures(e).andR), "retry threshold drifted")
    eligible(e) := req.valid && saturated && io.sameOwner.map(_(e)).getOrElse(compare) &&
      (if (filtered) true.B else !killed)
    val clear = killed || incomingKilled || io.accepted(e)
    // The owner payload is irrelevant while untracked. Hold it independently
    // of the grants and select the counter's three possible updates directly.
    tracked(e)  := !clear && (req.valid || tracked(e))
    when(req.valid)(owners(e) := req.bits)
    val count = failures(e)
    val next = Mux(same, Mux(io.readFailed(e) && !count.andR, count + 1.U, count), io.readFailed(e).asUInt)
    saturated   := !clear && Mux(
      req.valid,
      same && (count.andR || (io.readFailed(e) && count === ((1 << count.getWidth) - 2).U)),
      saturated,
    )
    failures(e) := Mux(clear, 0.U, Mux(req.valid, next, count))
  }
  // Start at the successor of the previous winner. Both searches run in
  // parallel, including wrap-around from the last EXU.
  val preferred = eligible.asUInt & suffix
  val chosen    = VecInit((0 until nExu).map { e =>
    // A lower index wins in each half. A request in the suffix always
    // precedes one in the wrapped part of the ring.
    val preceding = (0 until nExu).filter(_ != e).map { j =>
      eligible(j) && (if (j < e) suffix(j) || !suffix(e) else suffix(j) && !suffix(e))
    }
    eligible(e) && !preceding.foldLeft(false.B)(_ || _)
  }).asUInt
  assert(
    chosen === Mux(preferred.orR, PriorityEncoderOH(preferred), PriorityEncoderOH(eligible.asUInt)),
    "rotating retry priority lost the first eligible owner",
  )
  io.boostExuOH := chosen
  when(chosen.orR) {
    suffix := VecInit(
      (0 until nExu).map(e => chosen(nExu - 1) || (if (e == 0) false.B else chosen(e - 1, 0).orR))
    ).asUInt
  }
  assert(PopCount(chosen) <= 1.U, "multiple boosted read requests")
}
