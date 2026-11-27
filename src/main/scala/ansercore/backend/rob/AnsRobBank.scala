package ansercore.backend.rob

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles.BundleParams
import ansercore.backend.rename.AnsRenameRedirect

class AnsRobBankIO(val params: BundleParams, val config: AnsRobParams) extends Bundle {
  val readAddr         = Input(UInt(config.rowAddrWidth.W))
  val readData         = Output(new AnsRobEntry(params))
  val writeAddr        = Input(UInt(config.rowAddrWidth.W))
  val writeData        = Input(Valid(new AnsRobEntry(params)))
  val updateData       = Output(new AnsRobEntry(params))
  val clear            = Input(Vec(config.bankEntries, Bool()))
  val writeback        = Input(Vec(config.writebackPorts, Valid(new AnsRobWriteback(params))))
  val redirect         = Input(Valid(new AnsRenameRedirect(params)))
  val hasBlockBackward = Output(Bool())
  val hasWaitForward   = Output(Bool())
}

/** Register bank: allocation and all completion ports are merged once per row. Read data includes completion
  * forwarding, but never same-cycle allocation.
  */
class AnsRobBank(val params: BundleParams, val config: AnsRobParams) extends Module {
  val io          = IO(new AnsRobBankIO(params, config))
  val entries     = RegInit(VecInit(Seq.fill(config.bankEntries)(0.U.asTypeOf(new AnsRobEntry(params)))))
  val updated     = Wire(Vec(config.bankEntries, new AnsRobEntry(params)))
  val redirectPtr = AnsRobPtr.fromUInt(io.redirect.bits.robIdx, config)

  for (row <- 0 until config.bankEntries) {
    val old            = entries(row)
    val allocate       = io.writeData.valid && io.writeAddr === row.U
    val base           = Mux(allocate, io.writeData.bits, old)
    val killed         = io.redirect.valid &&
      AnsRobPtr.fromUInt(base.robIdx, config).needFlush(redirectPtr, io.redirect.bits.flushItself)
    val hits           = io.writeback.map(wb =>
      wb.valid && base.valid && wb.bits.robIdx === base.robIdx && !killed && !base.exceptionBits.orR && !base.replayInst
    )
    val events         = io.writeback.zip(hits).map { case (wb, hit) => Mux(hit, wb.bits.eventMask, 0.U) }
    val completionMask = events.reduce(_ | _)
    val fault          = io.writeback.zip(hits).map { case (wb, hit) =>
      hit && (wb.bits.exceptionBits.orR || wb.bits.replayInst)
    }
    val firstFault     = PriorityMux(fault.zip(io.writeback.map(_.bits)))
    val result         = WireInit(base)
    result.completed     := base.completed | completionMask
    result.exceptionBits := base.exceptionBits |
      io.writeback.zip(hits).map { case (wb, hit) => Mux(hit, wb.bits.exceptionBits, 0.U) }.reduce(_ | _)
    result.replayInst    := base.replayInst ||
      io.writeback.zip(hits).map { case (wb, hit) => hit && wb.bits.replayInst }.reduce(_ || _)
    result.flushPipe     := base.flushPipe ||
      io.writeback.zip(hits).map { case (wb, hit) => hit && wb.bits.flushPipe }.reduce(_ || _)
    result.wflags        := base.wflags ||
      io.writeback.zip(hits).map { case (wb, hit) => hit && wb.bits.writeFflags }.reduce(_ || _)
    result.fflags        := base.fflags |
      io.writeback
        .zip(hits)
        .map { case (wb, hit) => Mux(hit && wb.bits.writeFflags, wb.bits.fflags, 0.U) }
        .reduce(_ | _)
    result.mmio          := base.mmio ||
      io.writeback.zip(hits).map { case (wb, hit) => hit && wb.bits.mmio }.reduce(_ || _)
    when(fault.reduce(_ || _)) {
      result.trapValue := firstFault.trapValue
      // A terminal fault may cancel the other store half; it must not wait forever.
      result.completed := base.expected
      assert(base.instrSize === 1.U, "fault-capable instructions cannot share a ROB entry")
    }
    for ((wb, port) <- io.writeback.zipWithIndex) {
      when(hits(port)) {
        assert((base.expected & wb.bits.eventMask).orR, "unexpected ROB completion kind")
        // Repeated events never change the count. Producers must deliver exactly once.
        assert(!(base.completed & wb.bits.eventMask).orR, "duplicate ROB completion")
        for (earlier <- 0 until port) {
          assert(!(hits(earlier) && (events(earlier) & events(port)).orR), "duplicate same-cycle ROB completion")
        }
        when(wb.bits.flushTarget.valid)(result.flushTarget := wb.bits.flushTarget)
      }
    }
    // Completion forwarding only applies to an existing allocation.
    updated(row)         := Mux(allocate, old, result)
    val next = WireInit(result)
    when((io.clear(row) && !allocate) || killed)(next.valid := false.B)
    entries(row) := next
  }

  io.readData         := updated(io.readAddr)
  io.updateData       := entries(io.writeAddr)
  io.hasBlockBackward := entries.map(e => e.valid && e.blockBackward).reduce(_ || _)
  io.hasWaitForward   := entries.map(e => e.valid && e.waitForward).reduce(_ || _)
}
