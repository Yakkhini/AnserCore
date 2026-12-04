package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams

/** Single ownership of architectural state; supervisor aliases never duplicate registers. */
class AnsCsrRegisters(val params: BundleParams = BundleParams()) extends Module {
  val io      = IO(new Bundle {
    val write   = Input(Valid(new AnsCsrWrite))
    val trap    = Input(Valid(new AnsCsrTrapEvent))
    val xret    = Input(Valid(Bool())) // true=MRET, false=SRET
    val retired = Input(UInt(params.uop.retiredWidth(params.commitWidth).W))
    val fflags  = Input(Valid(UInt(5.W)))
    val dirtyFs = Input(Bool())
    val state   = Output(new AnsCsrState)
  })
  val initial = WireInit(0.U.asTypeOf(new AnsCsrState))
  initial.privilege := 3.U
  initial.stimecmp  := "hffffffffffffffff".U
  val state                       = RegInit(initial)
  val next                        = WireInit(state)
  // A write to minstret replaces the increment attributable to that instruction.
  // Serialized execution guarantees its retirement is the next nonempty retirement event.
  val instretWritePending         = RegInit(false.B)
  val retired                     = io.retired - Mux(instretWritePending && io.retired.orR, 1.U, 0.U)
  when(io.retired.orR)(instretWritePending         := false.B)
  import AnsCsrField._
  when(!state.mcountinhibit(0))(next.mcycle        := state.mcycle + 1.U)
  when(!state.mcountinhibit(2))(next.minstret      := state.minstret + retired)
  when(io.fflags.valid)(next.fcsr                  := state.fcsr | io.fflags.bits)
  when(io.dirtyFs || io.fflags.valid)(next.mstatus := replace(state.mstatus, (BigInt(3) << 13).U, BigInt(3) << 13))
  when(io.write.valid) {
    val value = io.write.bits.data
    switch(io.write.bits.addr) {
      is("h300".U) {
        val status = replace(state.mstatus, value, statusMask)
        next.mstatus := Mux(value(12, 11) === 2.U, replace(status, 0.U, BigInt(3) << 11), status)
      }
      is("h100".U)(next.mstatus       := replace(state.mstatus, value, supervisorMask))
      is("h302".U)(next.medeleg       := value & exceptionMask.U)
      is("h303".U)(next.mideleg       := value & delegationMask.U)
      is("h304".U)(next.mie           := value & interruptMask.U)
      is("h104".U)(next.mie           := (state.mie & ~state.mideleg) | (value & state.mideleg & delegationMask.U))
      is("h344".U) {
        val mask = Mux(state.menvcfg(63), 0x202.U(64.W), 0x222.U(64.W))
        next.mip := (state.mip & ~mask) | (value & mask)
      }
      is("h144".U)(next.mip           := bit(state.mip, 1, Mux(state.mideleg(1), value(1), state.mip(1))))
      is("h305".U)(next.mtvec         := tvec(value))
      is("h105".U)(next.stvec         := tvec(value))
      is("h340".U)(next.mscratch      := value)
      is("h140".U)(next.sscratch      := value)
      is("h341".U)(next.mepc          := value & "hfffffffffffffffe".U)
      is("h141".U)(next.sepc          := value & "hfffffffffffffffe".U)
      is("h342".U)(next.mcause        := value)
      is("h142".U)(next.scause        := value)
      is("h343".U)(next.mtval         := value)
      is("h143".U)(next.stval         := value)
      is("h306".U)(next.mcounteren    := value & 7.U)
      is("h106".U)(next.scounteren    := value & 7.U)
      is("h320".U)(next.mcountinhibit := value & 5.U)
      is("h30a".U)(next.menvcfg       := value & (BigInt(1) << 63).U)
      is("h14d".U)(next.stimecmp      := value)
      is("hb00".U)(next.mcycle        := value)
      is("hb02".U) { next.minstret := value; instretWritePending := true.B }
      is("h001".U) {
        next.fcsr    := Cat(state.fcsr(7, 5), value(4, 0));
        next.mstatus := replace(state.mstatus, (BigInt(3) << 13).U, BigInt(3) << 13)
      }
      is("h002".U) {
        next.fcsr    := Cat(value(2, 0), state.fcsr(4, 0));
        next.mstatus := replace(state.mstatus, (BigInt(3) << 13).U, BigInt(3) << 13)
      }
      is("h003".U) {
        next.fcsr := value(7, 0); next.mstatus := replace(state.mstatus, (BigInt(3) << 13).U, BigInt(3) << 13)
      }
    }
  }
  when(io.xret.valid) {
    val machine   = io.xret.bits
    val privilege = Mux(machine, state.mstatus(12, 11), Cat(0.U(1.W), state.mstatus(8)))
    val m         = replace(bit(bit(state.mstatus, 3, state.mstatus(7)), 7, true.B), 0.U, BigInt(3) << 11)
    val s         = bit(bit(bit(state.mstatus, 1, state.mstatus(5)), 5, true.B), 8, false.B)
    val status    = Mux(machine, m, s)
    next.mstatus   := Mux(privilege =/= 3.U, bit(status, 17, false.B), status)
    next.privilege := privilege
  }
  when(io.trap.valid) {
    val event = io.trap.bits
    next.privilege := event.privilege
    when(event.privilege === 3.U) {
      next.mstatus := replace(
        bit(bit(state.mstatus, 7, state.mstatus(3)), 3, false.B),
        state.privilege << 11,
        BigInt(3) << 11,
      )
      next.mepc    := event.epc & "hfffffffffffffffe".U
      next.mcause  := event.cause
      next.mtval   := event.tval
    }.otherwise {
      next.mstatus := bit(bit(bit(state.mstatus, 5, state.mstatus(1)), 1, false.B), 8, state.privilege === 1.U)
      next.sepc    := event.epc & "hfffffffffffffffe".U
      next.scause  := event.cause
      next.stval   := event.tval
    }
  }
  assert(
    PopCount(Seq(io.write.valid, io.xret.valid, io.trap.valid)) <= 1.U,
    "CSR architectural events must be serialized",
  )
  state := next
  io.state := state
}
