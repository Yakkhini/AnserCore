// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.rob

import ansercore.backend.BackendParameters.ftqParameters

import ansercore.frontend.ftq.FTQPtr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._
import ansercore.backend.exu.csr._
import ansercore.BackendFetchAction

/** One owned context; protocol messages below are combinational views. */
class RobBoundaryContext(val params: BundleParams) extends Bundle {
  // Full ROB pointer including wrap: flush this position and every younger instruction.
  // An already established post-retirement boundary may point at an unoccupied position.
  val flushStartRobIdx = UInt(params.robIndexWidth.W)
  val cause            = UInt(6.W)
  val trapValue        = UInt(params.xlen.W)
  val ftqPtr           = new FTQPtr
  val ftqOffset        = UInt(params.ftqOffsetWidth.W)
  val ftqValid         = Bool()
  val fault            = Bool()
  val replay           = Bool()
}

/** Pending PC lookup contains no PC value yet. */
class RobPendingBoundary(params: BundleParams) extends RobBoundaryContext(params) {
  val tvalIsPcRelative = Bool()
}
class RobBoundaryInfo(params: BundleParams)    extends RobBoundaryContext(params) {
  val pc               = UInt(params.pcWidth.W)
  val resumeSequential = Bool()
}
class RobBoundary(val params: BundleParams)    extends Module                     {
  val io                = IO(new Bundle {
    val capture                  = Input(Valid(new RobBoundaryInfo(params)))
    val interrupt                = Input(Valid(new InterruptInfo))
    val trapRequest              = Decoupled(new TrapRequest(params))
    val trapResponse             = Flipped(Decoupled(new TrapResponse(params)))
    val flush                    = Output(Valid(new RobFlushInfo(params)))
    val flushAccepted            = Input(Bool())
    // Registered ownership blocks retirement after capture.
    val hasSavedBoundary         = Output(Bool())
    // Include the capture cycle so younger work cannot cross the boundary during handoff.
    val boundaryProtectionActive = Output(Bool())
  })
  val boundaryValid     = RegInit(false.B)
  // Once accepted, wait for the matching response even if the interrupt candidate disappears.
  val trapAccepted      = RegInit(false.B)
  val savedBoundary     = Reg(new RobBoundaryInfo(params))
  val acceptedInterrupt = RegInit(false.B)
  io.hasSavedBoundary                  := boundaryValid
  io.boundaryProtectionActive          := boundaryValid || io.capture.valid
  io.trapRequest.valid                 := boundaryValid && !trapAccepted &&
    (savedBoundary.fault || (!savedBoundary.replay && io.interrupt.valid))
  io.trapRequest.bits.flushStartRobIdx := savedBoundary.flushStartRobIdx
  io.trapRequest.bits.pc               := savedBoundary.pc
  io.trapRequest.bits.cause            := Mux(savedBoundary.fault, savedBoundary.cause, io.interrupt.bits.cause)
  io.trapRequest.bits.trapValue        := savedBoundary.trapValue
  io.trapRequest.bits.isInterrupt      := !savedBoundary.fault
  io.trapRequest.bits.targetPrivilege  := io.interrupt.bits.targetPrivilege
  io.flush.valid                       := boundaryValid && Mux(trapAccepted, io.trapResponse.valid, !io.trapRequest.valid)
  io.flush.bits                        := 0.U.asTypeOf(io.flush.bits)
  io.flush.bits.robIdx                 := savedBoundary.flushStartRobIdx
  io.flush.bits.ftqPtr                 := savedBoundary.ftqPtr
  io.flush.bits.ftqOffset              := savedBoundary.ftqOffset
  io.flush.bits.ftqValid               := savedBoundary.ftqValid
  io.flush.bits.target                 := Mux(trapAccepted, io.trapResponse.bits.target, savedBoundary.pc)
  io.flush.bits.flushItself            := true.B
  io.flush.bits.replayInst             := savedBoundary.replay
  io.flush.bits.isInterrupt            := trapAccepted && acceptedInterrupt
  io.flush.bits.fetchAction            := Mux(
    savedBoundary.replay,
    BackendFetchAction.replayInst,
    Mux(trapAccepted || !savedBoundary.resumeSequential, BackendFetchAction.useTarget, BackendFetchAction.nextInst),
  )
  io.trapResponse.ready                := boundaryValid && trapAccepted && io.flushAccepted
  when(io.capture.valid) {
    assert(!boundaryValid, "only one precise boundary may be outstanding")
    savedBoundary := io.capture.bits
    boundaryValid := true.B
    trapAccepted  := false.B
  }
  when(io.trapRequest.fire) { trapAccepted := true.B; acceptedInterrupt := io.trapRequest.bits.isInterrupt }
  when(io.flush.valid && io.flushAccepted) { boundaryValid := false.B; trapAccepted := false.B }
  when(boundaryValid && trapAccepted && io.trapResponse.valid)(
    assert(io.trapResponse.bits.flushStartRobIdx === savedBoundary.flushStartRobIdx, "stale CSR target")
  )
}
