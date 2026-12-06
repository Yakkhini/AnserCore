package ansercore.backend.exu.csr

import ansercore.backend.exu.{AnsExecKind, AnsExecRequest, AnsExecResult}
import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

/** Refetch is independent of serialization and interrupt reevaluation; unreviewed writes remain conservative. */
private[csr] object AnsCsrWritePolicy {
  private val trapState        = Seq(0x340, 0x140, 0x341, 0x141, 0x342, 0x142, 0x343, 0x143, 0x305, 0x105, 0x302)
  private val counters         = Seq(0xb00, 0xb02, 0x320, 0x306, 0x106)
  private val interruptControl = Seq(0x304, 0x104, 0x344, 0x144, 0x303)
  // menvcfg currently implements only STCE. Revisit this classification when adding other fields.
  private val timerControl     = Seq(0x30a, 0x14d)
  private val withoutRefetch   = trapState ++ counters ++ interruptControl ++ timerControl

  def requiresRefetch(addr: UInt): Bool = !withoutRefetch.map(a => addr === a.U(12.W)).reduce(_ || _)
}

/** Non-speculative CSR execution and single-outstanding precise trap transactions. */
class AnsCsr(val params: BundleParams = BundleParams(), val config: AnsCsrParams = AnsCsrParams()) extends Module {
  require(params.xlen == 64 && params.pcWidth <= 64)
  val io     = IO(new Bundle {
    val serialPc       = Output(Valid(new ansercore.backend.datapath.AnsSerialPc(params)))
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
  val regs   = Module(new AnsCsrRegisters(params))
  val filter = Module(new AnsCsrInterrupt)
  val permit = Module(new AnsCsrPermit)
  val s      = regs.io.state
  filter.io.state    := s
  filter.io.platform := io.platform
  io.interrupt       := filter.io.candidate
  io.wfiWake         := filter.io.wake
  io.state           := s
  regs.io.retired    := io.retired
  regs.io.fflags     := io.fflags
  regs.io.dirtyFs    := io.dirtyFs
  val in      = io.exec.bits.full
  val addr    = in.imm(11, 0)
  val access  = CSROpType.isCsrAccess(in.fuOpType)
  val cmd     = CSROpType.csrCmd(in.fuOpType)
  val write   = access && (cmd === 1.U || in.instr(19, 15) =/= 0.U)
  val read    = access && (cmd =/= 1.U || in.instr(11, 7) =/= 0.U)
  val source  = Mux(CSROpType.needImm(in.fuOpType), in.instr(19, 15), in.src(0))
  val readMap = Seq(
    0x300 -> AnsCsrField.statusRead(s.mstatus),
    0x100 -> (AnsCsrField
      .statusRead(s.mstatus) & ((BigInt(1) << 63) | (BigInt(3) << 32) | AnsCsrField.supervisorMask).U),
    0x301 -> config.misa.U(64.W),
    0x302 -> s.medeleg,
    0x303 -> s.mideleg,
    0x304 -> s.mie,
    0x104 -> (s.mie & s.mideleg),
    0x344 -> filter.io.pending,
    0x144 -> (filter.io.pending & s.mideleg),
    0x305 -> s.mtvec,
    0x105 -> s.stvec,
    0x340 -> s.mscratch,
    0x140 -> s.sscratch,
    0x341 -> s.mepc,
    0x141 -> s.sepc,
    0x342 -> s.mcause,
    0x142 -> s.scause,
    0x343 -> s.mtval,
    0x143 -> s.stval,
    0x306 -> s.mcounteren,
    0x106 -> s.scounteren,
    0x320 -> s.mcountinhibit,
    0x30a -> s.menvcfg,
    0x14d -> s.stimecmp,
    0xb00 -> s.mcycle,
    0xb02 -> s.minstret,
    0xc00 -> s.mcycle,
    0xc01 -> filter.io.time,
    0xc02 -> s.minstret,
    0x001 -> s.fcsr(4, 0),
    0x002 -> s.fcsr(7, 5),
    0x003 -> s.fcsr,
    0xf11 -> 0.U(64.W),
    0xf12 -> 0.U(64.W),
    0xf13 -> 0.U(64.W),
    0xf14 -> io.platform.hartId,
  )
  val rdata   = MuxLookup(addr, 0.U(64.W))(readMap.map { case (a, value) => a.U(12.W) -> value })
  // RMW must not turn hardware SEIP into a sticky software bit.
  val rmw     = Mux(addr === "h344".U, s.mip, Mux(addr === "h144".U, s.mip & s.mideleg, rdata))
  val wdata   = MuxLookup(cmd, source)(Seq(2.U -> (rmw | source), 3.U -> (rmw & ~source)))
  permit.io.state := s
  permit.io.addr  := addr
  permit.io.op    := in.fuOpType
  permit.io.known := readMap.map { case (a, _) => addr === a.U }.reduce(_ || _)
  permit.io.write := write
  io.decode       := permit.io.decode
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
  io.result.valid         := resultValid
  io.result.bits          := result
  io.target.valid         := targetValid
  io.target.bits          := target
  io.exec.ready           := io.head.valid && in.robIdx === io.head.bits && !resultValid && !targetValid && !serialPc.valid && !io.trap.valid
  io.trap.ready           := !resultValid && !targetValid
  when(io.result.fire)(resultValid := false.B)
  when(io.target.fire)(targetValid := false.B)
  val legal = io.exec.fire && !permit.io.illegal
  regs.io.write.valid     := legal && write
  regs.io.write.bits.addr := addr
  regs.io.write.bits.data := wdata
  regs.io.xret.valid      := legal && (in.fuOpType === CSROpType.mret || in.fuOpType === CSROpType.sret)
  regs.io.xret.bits       := in.fuOpType === CSROpType.mret
  when(regs.io.xret.valid) {
    serialPc.valid       := true.B
    serialPc.bits.robIdx := in.robIdx
    serialPc.bits.target := Mux(in.fuOpType === CSROpType.mret, s.mepc, s.sepc)
  }
  when(io.exec.fire) {
    val out = WireInit(0.U.asTypeOf(new ExuOutput(params, ExecutionUnitParams())))
    out.robIdx    := in.robIdx
    out.robUopIdx := in.robUopIdx
    out.pdest     := in.pdest
    out.fuType    := in.fuType
    out.intWen    := in.intWen && access && !permit.io.illegal
    out.ftqPtr    := in.ftqPtr
    out.ftqOffset := in.ftqOffset
    out.data(0)   := Mux(read, rdata, 0.U)
    val ecall      = in.fuOpType === CSROpType.ecall
    val breakpoint = in.fuOpType === CSROpType.ebreak
    val exception  = Mux(
      permit.io.illegal,
      (1 << ExceptionBits.illegalInstruction).U,
      Mux(
        ecall,
        Mux(
          s.privilege === 3.U,
          (1 << ExceptionBits.ecallM).U,
          Mux(s.privilege === 1.U, (1 << ExceptionBits.ecallS).U, (1 << ExceptionBits.ecallU).U),
        ),
        Mux(breakpoint, (1 << ExceptionBits.breakpoint).U, 0.U),
      ),
    )
    out.exceptionBits   := exception
    out.hasException    := exception.orR
    out.trapValue       := Mux(permit.io.illegal, Mux(in.instr(1, 0) === 3.U, in.instr, in.instr(15, 0)), 0.U)
    // WF/BB keeps younger instructions out until retirement. The combinational IRQ filter sees the
    // new state before this registered result completes, so ROB can capture an interrupt boundary
    // even when this write does not require refetch. Pipelining that filter requires a new interlock.
    out.commitSelfFlush := !exception.orR && (regs.io.xret.valid || (write && AnsCsrWritePolicy.requiresRefetch(addr)))
    result.fromFull(out)
    resultValid         := true.B
  }
  val trap = Module(new AnsCsrTrap(params))
  trap.io.request         := io.trap.bits
  trap.io.state           := s
  regs.io.trap.valid      := io.trap.fire
  regs.io.trap.bits       := trap.io.event
  when(io.trap.fire) {
    targetValid   := true.B
    target.cut    := io.trap.bits.cut
    target.target := trap.io.target
    assert(!io.exec.fire)
  }
}
