package ansercore.backend.exu.csr

import ansercore.backend.Bundles._
import ansercore.backend.datapath.AnsSerialPc
import ansercore.backend.exu.{AnsExecKind, AnsExecRequest, AnsExecResult}
import chisel3._
import chisel3.util._

/** Coordinates CSR instruction execution, architectural state, interrupts, and precise trap transactions. */
class AnsCsr(val params: BundleParams = BundleParams(), val config: AnsCsrParams = AnsCsrParams()) extends Module {
  require(params.xlen == 64 && params.pcWidth <= 64)

  val io = IO(new Bundle {
    val serialPc       = Output(Valid(new AnsSerialPc(params)))
    val serialConsumed = Input(Valid(UInt(params.robIndexWidth.W)))
    val exec           = Flipped(Decoupled(new AnsExecRequest(params, AnsExecKind.csr)))
    val result         = Decoupled(new AnsExecResult(params, "control"))
    val head           = Input(Valid(UInt(params.robIndexWidth.W)))
    val platform       = Input(new AnsCsrPlatformIO)
    val trap           = Flipped(Decoupled(new AnsTrapRequest(params)))
    val target         = Decoupled(new AnsTrapResponse(params))
    val interrupt      = Output(Valid(new AnsInterruptInfo))
    val wfiWake        = Output(Bool())
    val retired        = Input(UInt(params.uop.retiredWidth(params.commitWidth).W))
    val fflags         = Input(Valid(UInt(5.W)))
    val dirtyFs        = Input(Bool())
    val decode         = Output(new AnsCsrDecodeState)
    val state          = Output(new AnsCsrState)
  })

  val regs   = Module(new AnsCsrRegisters(params, config))
  val rw     = Module(new AnsCsrReadWrite(params))
  val filter = Module(new AnsCsrInterrupt)
  val permit = Module(new AnsCsrPermit)

  val events    = Module(new AnsCsrEvents(params))
  val pending   = Module(new AnsCsrInterruptPending)
  val privilege = RegInit(AnsPrivilege.MValue)
  when(events.io.out.privilege.valid)(privilege := events.io.out.privilege.bits)
  regs.io.privilege := privilege
  regs.io.events := events.io.out
  events.io.state := regs.io.eventState
  pending.io.state := regs.io.pendingState
  pending.io.platform := io.platform
  val s         = regs.io.state
  filter.io.state := regs.io.interruptState
  filter.io.pending := pending.io.pending
  io.interrupt := filter.io.candidate
  io.wfiWake := filter.io.wake
  io.state := s
  regs.io.retired := io.retired
  regs.io.fflags := io.fflags
  regs.io.dirtyFs := io.dirtyFs

  rw.io.request   := io.exec.bits
  rw.io.access    := regs.io.access
  regs.io.address := rw.io.address
  regs.io.pending := pending.io.pending
  regs.io.time    := pending.io.time
  regs.io.hartId  := io.platform.hartId

  permit.io.state  := regs.io.permitState
  permit.io.addr   := rw.io.address
  permit.io.op     := io.exec.bits.op.get
  permit.io.access := regs.io.access
  permit.io.write  := rw.io.write
  io.decode        := permit.io.decode

  val serialPc = RegInit(0.U.asTypeOf(io.serialPc))
  io.serialPc := serialPc
  when(io.serialConsumed.valid) {
    assert(serialPc.valid && serialPc.bits.robIdx === io.serialConsumed.bits, "stale xRET target consumption")
    serialPc.valid := false.B
  }

  val resultValid = RegInit(false.B)
  val result      = Reg(chiselTypeOf(io.result.bits))
  val targetValid = RegInit(false.B)
  val target      = Reg(chiselTypeOf(io.target.bits))
  io.result.valid := resultValid
  io.result.bits  := result
  io.target.valid := targetValid
  io.target.bits  := target

  io.exec.ready := io.head.valid && io.exec.bits.robIdx === io.head.bits &&
    !resultValid && !targetValid && !serialPc.valid && !io.trap.valid
  io.trap.ready := !resultValid && !targetValid
  when(io.result.fire)(resultValid := false.B)
  when(io.target.fire)(targetValid := false.B)

  val in = io.exec.bits.full
  regs.io.write.valid     := io.exec.fire && permit.io.legalWrite
  regs.io.write.bits.addr := rw.io.address
  regs.io.write.bits.data := rw.io.wdata
  events.io.mret          := io.exec.fire && permit.io.legalMret
  events.io.sret          := io.exec.fire && permit.io.legalSret
  val xretAccepted = events.io.mret || events.io.sret

  when(xretAccepted) {
    serialPc.valid       := true.B
    serialPc.bits.robIdx := in.robIdx
    serialPc.bits.target := events.io.out.target.bits
  }

  when(io.exec.fire) {
    val out = WireInit(0.U.asTypeOf(new ExuOutput(params, ExecutionUnitParams())))
    out.robIdx    := in.robIdx
    out.robUopIdx := in.robUopIdx
    out.pdest     := in.pdest
    out.fuType    := in.fuType
    out.intWen    := in.intWen && CSROpType.isCsrAccess(in.fuOpType) && !permit.io.illegal
    out.ftqPtr    := in.ftqPtr
    out.ftqOffset := in.ftqOffset
    out.data(0)   := Mux(rw.io.read, rw.io.rdata, 0.U)

    val ecall      = in.fuOpType === CSROpType.ecall
    val breakpoint = in.fuOpType === CSROpType.ebreak
    val exception  = Mux(
      permit.io.illegal,
      (BigInt(1) << ExceptionBits.illegalInstruction).U,
      Mux(
        ecall,
        Mux(
          s.privilege === AnsPrivilege.MValue,
          (BigInt(1) << ExceptionBits.ecallM).U,
          Mux(
            s.privilege === AnsPrivilege.SValue,
            (BigInt(1) << ExceptionBits.ecallS).U,
            (BigInt(1) << ExceptionBits.ecallU).U,
          ),
        ),
        Mux(breakpoint, (BigInt(1) << ExceptionBits.breakpoint).U, 0.U),
      ),
    )
    out.exceptionBits   := exception
    out.hasException    := exception.orR
    out.trapValue       := Mux(
      permit.io.illegal,
      Mux(in.instr(1, 0) === 3.U, in.instr, in.instr(15, 0)),
      0.U,
    )
    // The precise ROB boundary remains the interrupt serialization point; writes are visible to
    // the combinational filter immediately even if this address does not require a refetch.
    out.commitSelfFlush := !exception.orR &&
      (xretAccepted || (rw.io.write && regs.io.access.refetch))
    result.fromFull(out)
    resultValid         := true.B
  }

  val trap = Module(new AnsCsrTrapHandle(params))
  trap.io.request         := io.trap.bits
  trap.io.state           := regs.io.trapState
  events.io.trap          := io.trap.fire
  events.io.trapToS       := trap.io.toS
  events.io.trapRegisters := trap.io.registers
  events.io.trapTarget    := trap.io.target
  assert(
    PopCount(Seq(regs.io.write.valid, xretAccepted, io.trap.fire)) <= 1.U,
    "CSR writes and architectural events must be serialized",
  )
  when(io.trap.fire) {
    targetValid   := true.B
    target.cut    := io.trap.bits.cut
    target.target := events.io.out.target.bits
    assert(!io.exec.fire)
  }
}
