package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._
import ansercore.backend.exu.csr._

/** One owned context; protocol messages below are combinational views. */
class AnsRobBoundaryContext(val params: BundleParams) extends Bundle {
  val cut       = UInt(params.robIndexWidth.W)
  val cause     = UInt(6.W)
  val trapValue = UInt(params.xlen.W)
  val ftqPtr    = new FtqPtr(params)
  val ftqOffset = UInt(params.ftqOffsetWidth.W)
  val ftqValid  = Bool()
  val fault     = Bool()
  val replay    = Bool()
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
    val capture       = Input(Valid(new AnsRobBoundaryInfo(params)))
    val interrupt     = Input(Valid(new AnsInterruptInfo))
    val trap          = Decoupled(new AnsTrapRequest(params))
    val target        = Flipped(Decoupled(new AnsTrapResponse(params)))
    val flush         = Output(Valid(new AnsRobFlushInfo(params)))
    val flushAccepted = Input(Bool())
    val busy          = Output(Bool())
    val hold          = Output(Bool())
  })
  val valid             = RegInit(false.B)
  val waiting           = RegInit(false.B)
  val saved             = Reg(new AnsRobBoundaryInfo(params))
  val acceptedInterrupt = RegInit(false.B)
  io.busy                      := valid
  io.hold                      := valid || io.capture.valid
  io.trap.valid                := valid && !waiting && (saved.fault || (!saved.replay && io.interrupt.valid))
  io.trap.bits.cut             := saved.cut
  io.trap.bits.pc              := saved.pc
  io.trap.bits.cause           := Mux(saved.fault, saved.cause, io.interrupt.bits.cause)
  io.trap.bits.trapValue       := saved.trapValue
  io.trap.bits.isInterrupt     := !saved.fault
  io.trap.bits.targetPrivilege := io.interrupt.bits.targetPrivilege
  io.flush.valid               := valid && Mux(waiting, io.target.valid, !io.trap.valid)
  io.flush.bits                := 0.U.asTypeOf(io.flush.bits)
  io.flush.bits.robIdx         := saved.cut
  io.flush.bits.ftqPtr         := saved.ftqPtr
  io.flush.bits.ftqOffset      := saved.ftqOffset
  io.flush.bits.ftqValid       := saved.ftqValid
  io.flush.bits.target         := Mux(waiting, io.target.bits.target, saved.pc)
  io.flush.bits.flushItself    := true.B
  io.flush.bits.replayInst     := saved.replay
  io.flush.bits.isInterrupt    := waiting && acceptedInterrupt
  io.target.ready              := valid && waiting && io.flushAccepted
  when(io.capture.valid) {
    assert(!valid, "only one precise boundary may be outstanding")
    saved   := io.capture.bits
    valid   := true.B
    waiting := false.B
  }
  when(io.trap.fire) { waiting := true.B; acceptedInterrupt := io.trap.bits.isInterrupt }
  when(io.flush.valid && io.flushAccepted) { valid := false.B; waiting := false.B }
  when(valid && waiting && io.target.valid)(assert(io.target.bits.cut === saved.cut, "stale CSR target"))
}
