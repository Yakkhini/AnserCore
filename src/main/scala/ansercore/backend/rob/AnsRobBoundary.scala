package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._
import ansercore.backend.exu.csr._

/** One owned context; protocol messages below are combinational views. */
class AnsRobBoundaryContext(val params: BundleParams) extends Bundle {
  // Full ROB pointer including wrap: flush this position and every younger instruction.
  // A post-retirement or empty-ROB boundary may point at an unoccupied position.
  val flushStartRobIdx = UInt(params.robIndexWidth.W)
  val cause            = UInt(6.W)
  val trapValue        = UInt(params.xlen.W)
  val ftqPtr           = new FtqPtr(params)
  val ftqOffset        = UInt(params.ftqOffsetWidth.W)
  val ftqValid         = Bool()
  val fault            = Bool()
  val replay           = Bool()
}

/** Pending PC lookup contains no PC value yet. */
class AnsRobPendingBoundary(params: BundleParams) extends AnsRobBoundaryContext(params) {
  val tvalIsPcRelative = Bool()
}
class AnsRobBoundaryInfo(params: BundleParams)    extends AnsRobBoundaryContext(params) {
  val pc = UInt(params.pcWidth.W)
}
class AnsRobBoundary(val params: BundleParams)    extends Module                        {
  val io                = IO(new Bundle {
    val capture                  = Input(Valid(new AnsRobBoundaryInfo(params)))
    val interrupt                = Input(Valid(new AnsInterruptInfo))
    val trapRequest              = Decoupled(new AnsTrapRequest(params))
    val trapResponse             = Flipped(Decoupled(new AnsTrapResponse(params)))
    val flush                    = Output(Valid(new AnsRobFlushInfo(params)))
    val flushAccepted            = Input(Bool())
    // Registered ownership blocks retirement after capture.
    val hasSavedBoundary         = Output(Bool())
    // Include the capture cycle so younger work cannot cross the boundary during handoff.
    val boundaryProtectionActive = Output(Bool())
  })
  val boundaryValid     = RegInit(false.B)
  // Once accepted, wait for the matching response even if the interrupt candidate disappears.
  val trapAccepted      = RegInit(false.B)
  val savedBoundary     = Reg(new AnsRobBoundaryInfo(params))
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
