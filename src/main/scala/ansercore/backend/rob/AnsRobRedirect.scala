package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.rename.AnsRenameRedirect

/** One registered control broadcast, shared by all backend consumers and the frontend. */
class AnsRobRedirect(val params: BundleParams, val config: AnsRobParams, val branchPorts: Int) extends Module {
  val io         = IO(new Bundle {
    val rob      = Input(Valid(new AnsRobFlushInfo(params)))
    val branches = Input(Vec(branchPorts, Valid(new AnsRobFlushInfo(params))))
    val head     = Input(new AnsRobPtr(config))
    val tail     = Input(new AnsRobPtr(config))
    val out      = Output(Valid(new AnsRobFlushInfo(params)))
    val control  = Output(Valid(new AnsRenameRedirect(params)))
  })
  val broadcast  = RegInit(0.U.asTypeOf(io.out))
  val candidates = io.branches.map { branch =>
    val candidate  = WireInit(branch)
    val distance   = (branch.bits.robIdx - io.head.toUInt)(config.ptrWidth - 1, 0)
    val occupancy  = (io.tail.toUInt - io.head.toUInt)(config.ptrWidth - 1, 0)
    val superseded = broadcast.valid && AnsRobPtr
      .fromUInt(branch.bits.robIdx, config)
      .needFlush(AnsRobPtr.fromUInt(broadcast.bits.robIdx, config), true.B)
    candidate.valid := branch.valid && distance < occupancy && !superseded
    candidate
  }
  val selected   = candidates.foldLeft(io.rob) { (old, candidate) =>
    val next = WireInit(old)
    when(
      candidate.valid && (!old.valid ||
        AnsRobPtr.fromUInt(candidate.bits.robIdx, config).isBefore(AnsRobPtr.fromUInt(old.bits.robIdx, config)))
    ) {
      next := candidate
    }
    next
  }
  broadcast := selected
  io.out                      := broadcast
  io.control.valid            := broadcast.valid
  io.control.bits.robIdx      := broadcast.bits.robIdx
  io.control.bits.flushItself := broadcast.bits.flushItself
  io.control.bits.isInterrupt := broadcast.bits.isInterrupt
}
