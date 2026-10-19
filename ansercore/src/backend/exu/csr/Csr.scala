// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

import ansercore.backend.Bundles._
import ansercore.backend.datapath.XretTarget
import ansercore.backend.exu.{ExecKind, ExecRequest, ExecResult}
import chisel3._
import chisel3.util._

/** Coordinates CSR instruction execution, architectural state, interrupts, and precise trap transactions.
  *
  * Individual CSR modules own their fields. This module owns the current privilege and held responses, and turns
  * accepted requests into software writes or architectural events. Interrupt candidates are combinational; ROB chooses
  * the precise boundary and supplies the PC before a trap can update state.
  */
class Csr(val params: BundleParams = BundleParams(), val config: CsrParams = CsrParams()) extends Module {
  require(params.xlen == 64 && params.pcWidth <= 64)

  val io = IO(new Bundle {
    // Keep an accepted xRET's EPC value until the PC service captures it for that instruction's
    // successor query. Consumption acknowledges PC capture, not completion of the frontend redirect.
    val xretTarget         = Output(Valid(new XretTarget(params)))
    val xretTargetConsumed = Input(Valid(UInt(params.robIndexWidth.W)))

    // CSR/system instructions arrive through the EXU control path. Results carry the old CSR value,
    // completion information, or an exception back through EXU writeback to the destination and ROB.
    val exec     = Flipped(Decoupled(new ExecRequest(params, ExecKind.csr)))
    val result   = Decoupled(new ExecResult(params, "control"))
    // ROB advertises the instruction currently allowed to perform a non-speculative operation.
    val head     = Input(Valid(UInt(params.robIndexWidth.W)))
    // Platform interrupt levels, a valid time sample, and the hart identifier.
    val platform = Input(new CsrPlatformIO)

    // ROB supplies a precise exception/interrupt request with PC, cause, tval, and flush boundary.
    // The response returns the handler entry and the same boundary; ROB controls the redirect.
    val trapRequest  = Flipped(Decoupled(new TrapRequest(params)))
    val trapResponse = Decoupled(new TrapResponse(params))
    // A candidate proposes a cause and destination privilege; it does not itself enter a trap.
    val interrupt    = Output(Valid(new InterruptInfo))
    // WFI may wake on a locally enabled pending source even when global enable prevents a trap.
    val wfiWake      = Output(Bool())

    // Committed updates from ROB: architectural instruction count, accrued FP flags, and FP dirty state.
    val retired    = Input(UInt(params.uop.retiredWidth(params.commitWidth).W))
    val fflags     = Input(Valid(UInt(5.W)))
    val dirtyFs    = Input(Bool())
    // Continuously derived legality conditions go through CtrlBlock to each decode lane.
    val decode     = Output(new CsrDecodeState)
    // Raw stored-state view for debug and consumers such as dynamic rounding mode selection.
    // This is not necessarily the software read view, which can include fixed or derived bits.
    val state      = Output(new CsrState)
    val mmuContext = Output(new CsrMmuContext)
  })

  // Split instruction semantics, address bindings/storage, access checks, and interrupt qualification.
  // These modules exchange combinational views; their boundaries do not introduce pipeline stages.
  val regs   = Module(new CsrRegisters(params, config))
  val rw     = Module(new CsrReadWrite(params))
  val filter = Module(new CsrInterrupt)
  val permit = Module(new CsrPermit)

  // Events compute field updates for MRET/SRET and M/S trap entry. Pending combines software bits,
  // platform levels, and the Sstc timer before the interrupt filter applies enables and priority.
  val events  = Module(new CsrEvents(params))
  val pending = Module(new CsrInterruptPending)

  // Keep one current privilege register here; regs only forwards it in consumer-specific views.
  // Accepted events update privilege and CSR fields at the same edge. Event modules own no storage.
  val privilege = RegInit(Privilege.MValue)
  when(events.io.out.privilege.valid)(privilege := events.io.out.privilege.bits)
  regs.io.privilege := privilege
  regs.io.events := events.io.out
  events.io.state := regs.io.eventState

  // Pending is shared by software-visible xip reads and candidate selection. Neither a pending bit
  // nor a selected candidate writes trap context; ROB must first send an accepted trap transaction.
  pending.io.state    := regs.io.pendingState
  pending.io.platform := io.platform
  val s = regs.io.state
  filter.io.state   := regs.io.interruptState
  filter.io.pending := pending.io.pending
  io.interrupt      := filter.io.candidate
  io.wfiWake        := filter.io.wake
  io.state          := s
  io.mmuContext     := regs.io.mmuContext

  // Register owners handle these local updates independently of exec/trap acceptance. Field-level
  // enables support independent inputs at this module boundary. In the integrated backend,
  // ROB boundary protection prevents retirement updates from coinciding with trap acceptance.
  regs.io.retired := io.retired
  regs.io.fflags  := io.fflags
  regs.io.dirtyFs := io.dirtyFs

  // ReadWrite derives the address and CSRRW/CSRRS/CSRRC read/write intent. Registers returns both the
  // software read value and the RMW base; these differ for pending bits such as externally driven SEIP.
  rw.io.request   := io.exec.bits
  rw.io.access    := regs.io.access
  regs.io.address := rw.io.address
  // Live platform/pending views supplement stored fields when software reads the corresponding CSRs.
  regs.io.pending := pending.io.pending
  regs.io.time    := pending.io.time
  regs.io.hartId  := io.platform.hartId

  // Permit checks address properties, current privilege/state restrictions, and system instructions.
  // Its legalWrite/legalMret/legalSret outputs are decisions, not transaction acceptance pulses.
  permit.io.state  := regs.io.permitState
  permit.io.addr   := rw.io.address
  permit.io.op     := io.exec.bits.op.get
  permit.io.access := regs.io.access
  permit.io.write  := rw.io.write
  io.decode        := permit.io.decode

  // Capture EPC at xRET acceptance rather than rereading it during a later ROB successor query.
  // The ROB index ties the saved target to one instruction; only a matching PC-service ack releases it.
  val xretTarget = RegInit(0.U.asTypeOf(io.xretTarget))
  io.xretTarget := xretTarget
  when(io.xretTargetConsumed.valid) {
    assert(xretTarget.valid && xretTarget.bits.robIdx === io.xretTargetConsumed.bits, "stale xRET target consumption")
    xretTarget.valid := false.B
  }

  // Hold execution results and trap targets in separate response slots. The data is meaningful only
  // while its valid bit is set and remains stable under backpressure; waiting never repeats updates.
  val resultValid       = RegInit(false.B)
  val result            = Reg(chiselTypeOf(io.result.bits))
  val trapResponseValid = RegInit(false.B)
  val trapResponseReg   = Reg(chiselTypeOf(io.trapResponse.bits))
  io.result.valid       := resultValid
  io.result.bits        := result
  io.trapResponse.valid := trapResponseValid
  io.trapResponse.bits  := trapResponseReg

  // Accept exec only at the authorized ROB head and with no outstanding response/return target.
  // A presented trap request blocks exec, ensuring software writes and architectural events serialize.
  io.exec.ready                    := io.head.valid && io.exec.bits.robIdx === io.head.bits &&
    !resultValid && !trapResponseValid && !xretTarget.valid && !io.trapRequest.valid
  // Trap acceptance does not wait for xretTarget consumption: ROB supplies the precise trap PC,
  // and an already captured return target remains available until the PC service acknowledges it.
  io.trapRequest.ready             := !resultValid && !trapResponseValid
  when(io.result.fire)(resultValid             := false.B)
  when(io.trapResponse.fire)(trapResponseValid := false.B)

  // A legal instruction changes state only when accepted. Software writes use the register write
  // path; xRET uses an Event to update the status stack and privilege without rewriting the EPC.
  val in = io.exec.bits.full
  regs.io.write.valid     := io.exec.fire && permit.io.legalWrite
  regs.io.write.bits.addr := rw.io.address
  regs.io.write.bits.data := rw.io.wdata
  events.io.mret          := io.exec.fire && permit.io.legalMret
  events.io.sret          := io.exec.fire && permit.io.legalSret
  val xretAccepted = events.io.mret || events.io.sret

  // Save the return destination before any later trap can overwrite the corresponding EPC.
  when(xretAccepted) {
    xretTarget.valid       := true.B
    xretTarget.bits.robIdx := in.robIdx
    xretTarget.bits.target := events.io.out.target.bits
  }

  // Form one held completion per accepted instruction. Return the pre-write CSR value when the
  // instruction requests a read; illegal accesses must not write a normal integer destination.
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

    // Report synchronous exceptions through normal writeback first. ECALL/EBREAK are permitted
    // instructions that deliberately raise exceptions; they do not save trap context at this point.
    // ExceptionBits is ROB's internal bitmap layout, not an architectural mcause/scause encoding.
    val ecall      = in.fuOpType === CSROpType.ecall
    val breakpoint = in.fuOpType === CSROpType.ebreak
    val exception  = Mux(
      permit.io.illegal,
      (BigInt(1) << ExceptionBits.illegalInstruction).U,
      Mux(
        ecall,
        Mux(
          s.privilege === Privilege.MValue,
          (BigInt(1) << ExceptionBits.ecallM).U,
          Mux(
            s.privilege === Privilege.SValue,
            (BigInt(1) << ExceptionBits.ecallS).U,
            (BigInt(1) << ExceptionBits.ecallU).U,
          ),
        ),
        Mux(breakpoint, (BigInt(1) << ExceptionBits.breakpoint).U, 0.U),
      ),
    )
    out.exceptionBits   := exception
    out.hasException    := exception.orR
    // For illegal instructions, carry the original 16/32-bit encoding as the trap-value candidate.
    // ROB resolves other exception-specific PC/tval information before sending the trap request.
    out.trapValue       := Mux(
      permit.io.illegal,
      Mux(in.instr(1, 0) === 3.U, in.instr, in.instr(15, 0)),
      0.U,
    )
    // Request a retirement-boundary flush for xRET or CSR writes whose policy requires refetch.
    // This flag does not redirect immediately. Updated CSR state feeds the combinational interrupt
    // filter without an added delay, even when the write itself does not require refetch.
    out.commitSelfFlush := !exception.orR &&
      (xretAccepted || (rw.io.write && regs.io.access.refetch))
    result.fromFull(out)
    resultValid         := true.B
  }

  // TrapHandle computes destination privilege, vector entry, and EPC/cause/tval from ROB's request.
  // It is combinational and owns no context registers. Only trapRequest.fire enables the selected TrapEntry
  // Event, whose field updates go to the actual CSR owners through regs.io.events above.
  val trapHandler = Module(new CsrTrapHandle(params))
  trapHandler.io.request := io.trapRequest.bits
  trapHandler.io.state   := regs.io.trapState
  events.io.trap         := io.trapRequest.fire
  events.io.trapToS      := trapHandler.io.toS
  events.io.trapPayload  := trapHandler.io.payload
  events.io.trapTarget   := trapHandler.io.target
  // Check the acceptance protocol; this assertion is not a priority arbiter for competing updates.
  assert(
    PopCount(Seq(regs.io.write.valid, xretAccepted, io.trapRequest.fire)) <= 1.U,
    "CSR writes and architectural events must be serialized",
  )
  // Save the entry address and flush start ROB index once, at the same edge as the trap context update. A later change
  // in interrupt level cannot cancel this accepted trap; keep its response until ROB accepts trapResponse.
  when(io.trapRequest.fire) {
    trapResponseValid                := true.B
    trapResponseReg.flushStartRobIdx := io.trapRequest.bits.flushStartRobIdx
    trapResponseReg.target           := events.io.out.target.bits
    assert(!io.exec.fire)
  }
}
