// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Address
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.rename.RenameRedirect
import ansercore.BackendFetchAction

/** One registered control broadcast, shared by all backend consumers and the frontend. */
class ROBRedirect(val params: BundleParams, val config: ROBParams, val branchPorts: Int) extends Module {
  val io                 = IO(new Bundle {
    val fetchMode              = Input(UInt(4.W))
    val preciseBoundaryPending = Input(Bool())
    val robAccepted            = Output(Bool())
    val branchAccepted         = Output(Vec(branchPorts, Bool()))
    val rob                    = Input(Valid(new ROBFlushInfo(params)))
    val branches               = Input(Vec(branchPorts, Valid(new BranchRedirect(params))))
    val head                   = Input(new ROBPtr(config))
    val tail                   = Input(new ROBPtr(config))
    val out                    = Output(Valid(new ansercore.BackendRedirect))
    val isInterrupt            = Output(Bool())
    val control                = Output(Valid(new RenameRedirect(params)))
  })
  val broadcast          = RegInit(0.U.asTypeOf(io.out))
  val control            = RegInit(0.U.asTypeOf(io.control))
  val isInterrupt        = RegInit(false.B)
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
    candidate.bits.fetchAction       := Mux(branch.bits.taken, BackendFetchAction.useTarget, BackendFetchAction.nextInst)
    val distance   = (branch.bits.robIdx - io.head.toUInt)(config.ptrWidth - 1, 0)
    val occupancy  = (io.tail.toUInt - io.head.toUInt)(config.ptrWidth - 1, 0)
    val superseded = broadcast.valid && ROBPtr
      .fromUInt(branch.bits.robIdx, config)
      .needFlush(ROBPtr.fromUInt(control.bits.robIdx, config), true.B)
    candidate.valid := !io.preciseBoundaryPending && branch.valid && distance < occupancy && !superseded
    when(io.preciseBoundaryPending && io.rob.valid && branch.valid && distance < occupancy && !superseded) {
      assert(
        ROBPtr
          .fromUInt(branch.bits.robIdx, config)
          .needFlush(ROBPtr.fromUInt(io.rob.bits.robIdx, config), io.rob.bits.flushItself),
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
        ROBPtr.fromUInt(candidate.bits.robIdx, config).isBefore(ROBPtr.fromUInt(old.bits.robIdx, config)))
      (Mux(take, candidate, old), Mux(take, (port + 1).U(sourceWidth.W), oldSource))
  }
  for (port <- candidates.indices) io.branchAccepted(port) := selected.valid && source === (port + 1).U
  // A rejected live candidate must be covered by the selected older flush boundary.
  candidates.zip(io.branchAccepted).foreach { case (candidate, accepted) =>
    when(candidate.valid && !accepted) {
      assert(
        selected.valid && ROBPtr
          .fromUInt(candidate.bits.robIdx, config)
          .needFlush(ROBPtr.fromUInt(selected.bits.robIdx, config), selected.bits.flushItself),
        "redirect arbitration dropped a surviving branch",
      )
    }
  }
  when(selected.valid) {
    assert(selected.bits.ftqValid, "frontend redirect requires a live FTQ position")
    assert(selected.bits.fetchAction =/= BackendFetchAction.waitForResume, "frontend waitForResume is not implemented")
    assert(
      Address.fetchFault(selected.bits.target, io.fetchMode) === 0.U && !selected.bits.target(0),
      p"frontend cannot represent redirect target: target=0x${Hexadecimal(selected.bits.target)} mode=${io.fetchMode} rob=${selected.bits.robIdx}",
    )
  }
  broadcast.valid := selected.valid
  broadcast.bits.redirectPosition.ptr    := selected.bits.ftqPtr
  broadcast.bits.redirectPosition.offset := selected.bits.ftqOffset
  broadcast.bits.target                  := selected.bits.target(ansercore.backend.BackendParameters.pcWidth, 1)
  broadcast.bits.fetchAction             := selected.bits.fetchAction
  broadcast.bits.mispredict              := selected.bits.isBranch
  control.valid                          := selected.valid
  control.bits.robIdx                    := selected.bits.robIdx
  control.bits.flushItself               := selected.bits.flushItself
  isInterrupt                            := selected.valid && selected.bits.isInterrupt
  io.robAccepted                         := selected.valid && source === 0.U
  io.out                                 := broadcast
  io.control                             := control
  io.isInterrupt                         := isInterrupt
}
