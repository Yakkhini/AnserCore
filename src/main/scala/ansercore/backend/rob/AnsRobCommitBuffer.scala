package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams

/** Read/refresh stage. A retiring line selects an already-read successor at the register input. */
class AnsRobCommitBuffer(val params: BundleParams, val config: AnsRobParams) extends Module {
  val io       = IO(new Bundle {
    val head               = Input(new AnsRobPtr(config))
    val recovering         = Input(Bool())
    // Walk shares the two read muxes, and prepares its next address before the next walk beat.
    val seek               = Input(Valid(new AnsRobPtr(config)))
    val current            = Input(Vec(config.bankCount, new AnsRobEntryView(params)))
    val next               = Input(Vec(config.bankCount, new AnsRobEntryView(params)))
    val currentTargetReady = Input(Vec(config.bankCount, Bool()))
    val nextTargetReady    = Input(Vec(config.bankCount, Bool()))
    val retired            = Input(Vec(config.bankCount, Bool()))
    val readRowOH          = Output(UInt(config.bankEntries.W))
    val lineTag            = Output(UInt((config.rowAddrWidth + 1).W))
    val valid              = Output(Bool())
    val consumed           = Output(Vec(config.bankCount, Bool()))
    val entries            = Output(Vec(config.bankCount, new AnsRobCommitEntry(params)))
  })
  val rowOH    = RegInit(1.U(config.bankEntries.W))
  val tag      = RegInit(0.U((config.rowAddrWidth + 1).W))
  val valid    = RegInit(false.B)
  val consumed = RegInit(0.U(config.bankCount.W))
  val group    = Reg(Vec(config.bankCount, new AnsRobCommitEntry(params)))
  val advance  = io.retired.last
  for (bank <- 0 until config.bankCount) {
    val current = Wire(new AnsRobCommitEntry(params))
    val next    = Wire(new AnsRobCommitEntry(params))
    current.fromStored(io.current(bank), io.currentTargetReady(bank))
    next.fromStored(io.next(bank), io.nextTargetReady(bank))
    group(bank) := Mux(advance, next, current)
  }
  valid := true.B
  consumed     := consumed | io.retired.asUInt
  when(advance) {
    rowOH    := Cat(rowOH(config.bankEntries - 2, 0), rowOH(config.bankEntries - 1))
    tag      := tag + 1.U
    consumed := 0.U
  }
  when(io.recovering) {
    rowOH    := UIntToOH(io.head.row, config.bankEntries)
    tag      := Cat(io.head.flag, io.head.row)
    valid    := tag === Cat(io.head.flag, io.head.row)
    consumed := VecInit((0 until config.bankCount).map(i => i.U < io.head.bank)).asUInt
  }
  when(io.seek.valid) {
    rowOH := UIntToOH(io.seek.bits.row, config.bankEntries)
    tag   := Cat(io.seek.bits.flag, io.seek.bits.row)
    valid := false.B
  }
  when(io.recovering || io.seek.valid) {
    assert(!io.retired.asUInt.orR, "ROB cache retired while being repositioned")
  }
  when(valid && !io.recovering) {
    assert(tag === Cat(io.head.flag, io.head.row), "ROB cache line lost the retirement head")
    for (i <- 0 until config.bankCount) {
      assert(consumed(i) === (i.U < io.head.bank), "ROB cache consumed mask lost its prefix")
    }
  }
  io.readRowOH := rowOH
  io.lineTag   := tag
  io.valid     := valid
  io.consumed  := consumed.asTypeOf(io.consumed)
  io.entries   := group
}
