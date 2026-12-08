package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.rename.AnsRenameRedirect

/** One registered control broadcast, shared by all backend consumers and the frontend. */
class AnsRobRedirect(val params: BundleParams, val config: AnsRobParams, val branchPorts: Int) extends Module {
  val io                 = IO(new Bundle {
    val preciseBoundaryPending = Input(Bool())
    val robAccepted            = Output(Bool())
    val branchAccepted         = Output(Vec(branchPorts, Bool()))
    val rob                    = Input(Valid(new AnsRobFlushInfo(params)))
    val branches               = Input(Vec(branchPorts, Valid(new AnsBranchRedirect(params))))
    val head                   = Input(new AnsRobPtr(config))
    val tail                   = Input(new AnsRobPtr(config))
    val out                    = Output(Valid(new AnsRobFlushInfo(params)))
    val control                = Output(Valid(new AnsRenameRedirect(params)))
  })
  val broadcast          = RegInit(0.U.asTypeOf(io.out))
  val candidates         = io.branches.map { branch =>
    val candidate = WireInit(0.U.asTypeOf(io.rob))
    candidate.bits.robIdx            := branch.bits.robIdx
    candidate.bits.ftqPtr            := branch.bits.ftqPtr
    candidate.bits.ftqOffset         := branch.bits.ftqOffset
    candidate.bits.target            := branch.bits.target
    candidate.bits.ftqValid          := true.B
    candidate.bits.isBranch          := true.B
    candidate.bits.taken             := branch.bits.taken
    candidate.bits.targetAccessFault := branch.bits.targetAccessFault
    val distance   = (branch.bits.robIdx - io.head.toUInt)(config.ptrWidth - 1, 0)
    val occupancy  = (io.tail.toUInt - io.head.toUInt)(config.ptrWidth - 1, 0)
    val superseded = broadcast.valid && AnsRobPtr
      .fromUInt(branch.bits.robIdx, config)
      .needFlush(AnsRobPtr.fromUInt(broadcast.bits.robIdx, config), true.B)
    candidate.valid := !io.preciseBoundaryPending && branch.valid && distance < occupancy && !superseded
    when(io.preciseBoundaryPending && io.rob.valid && branch.valid && distance < occupancy && !superseded) {
      assert(
        AnsRobPtr
          .fromUInt(branch.bits.robIdx, config)
          .needFlush(AnsRobPtr.fromUInt(io.rob.bits.robIdx, config), io.rob.bits.flushItself),
        "precise boundary suppressed a surviving branch result",
      )
    }
    candidate
  }
  // Carry the winning source alongside the payload: grant feedback never compares target addresses.
  // Source zero is the precise ROB request; a tie retains the older selection (ROB first).
  val sourceWidth        = log2Ceil(branchPorts + 1).max(1)
  val (selected, source) = candidates.zipWithIndex.foldLeft((io.rob, 0.U(sourceWidth.W))) {
    case ((old, oldSource), (candidate, port)) =>
      val take = candidate.valid && (!old.valid ||
        AnsRobPtr.fromUInt(candidate.bits.robIdx, config).isBefore(AnsRobPtr.fromUInt(old.bits.robIdx, config)))
      (Mux(take, candidate, old), Mux(take, (port + 1).U(sourceWidth.W), oldSource))
  }
  for (port <- candidates.indices) io.branchAccepted(port) := selected.valid && source === (port + 1).U
  // A rejected live candidate must be covered by the selected older flush boundary.
  candidates.zip(io.branchAccepted).foreach { case (candidate, accepted) =>
    when(candidate.valid && !accepted) {
      assert(
        selected.valid && AnsRobPtr
          .fromUInt(candidate.bits.robIdx, config)
          .needFlush(AnsRobPtr.fromUInt(selected.bits.robIdx, config), selected.bits.flushItself),
        "redirect arbitration dropped a surviving branch",
      )
    }
  }
  broadcast := selected
  io.robAccepted              := selected.valid && source === 0.U
  io.out                      := broadcast
  io.control.valid            := broadcast.valid
  io.control.bits.robIdx      := broadcast.bits.robIdx
  io.control.bits.flushItself := broadcast.bits.flushItself
}
