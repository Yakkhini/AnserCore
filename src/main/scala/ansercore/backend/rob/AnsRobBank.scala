package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.rename.AnsRenameRedirect

class AnsRobBankIO(val params: BundleParams, val config: AnsRobParams) extends Bundle {
  val head             = Input(new AnsRobPtr(config))
  val occupancy        = Input(UInt(config.occupancyWidth.W))
  val release          = Output(Vec(config.bankEntries, Valid(new ansercore.backend.Bundles.FtqPtr(params))))
  val readRowOH        = Input(UInt(config.bankEntries.W))
  val readData         = Output(new AnsRobEntryView(params))
  val nextReadData     = Output(new AnsRobEntryView(params))
  val writeAddr        = Input(UInt(config.rowAddrWidth.W))
  val writeData        = Input(Valid(new AnsRobEntry(params)))
  val updateData       = Output(new AnsRobEntryView(params))
  val clear            = Input(Vec(config.bankEntries, Bool()))
  val writeback        = Input(
    MixedVec(
      (if (config.writebackPorts == 14) AnsRobWbShape.backend else Seq.fill(config.writebackPorts)(AnsRobWbShape()))
        .map(s => Valid(new AnsRobWriteback(params, s)))
    )
  )
  val redirect         = Input(Valid(new AnsRenameRedirect(params)))
  val hasBlockBackward = Output(Bool())
}

/** Two parallel row reads. Selected-row bypass and array writes share the same merge function. */
class AnsRobBank(val params: BundleParams, val config: AnsRobParams, val bankIndex: Int = 0) extends Module {
  val io                                                                  = IO(new AnsRobBankIO(params, config))
  val entries                                                             = RegInit(VecInit(Seq.fill(config.bankEntries)(0.U.asTypeOf(new AnsRobEntry(params)))))
  def identity(entry: AnsRobEntry, row: UInt): AnsRobPtr                  = {
    val slot = Cat(row, bankIndex.U(config.bankAddrWidth.W))
    AnsRobPtr(entry.allocFlag, slot, config)
  }
  def complete(base: AnsRobEntry, row: UInt, check: Boolean): AnsRobEntry = {
    val killed    = io.redirect.valid && AnsRobPtr
      .fromUInt(identity(base, row).toUInt, config)
      .needFlush(AnsRobPtr.fromUInt(io.redirect.bits.robIdx, config), io.redirect.bits.flushItself)
    // A final fault seals the operation; residual cancellable work is discarded by redirect.
    val hits      =
      io.writeback.map(wb =>
        wb.valid && base.valid && wb.bits.robIdx === identity(base, row).toUInt && !killed && !base.faultFinal
      )
    val done      = PopCount(hits)
    val remaining = base.pendingWB -& done
    val result    = WireInit(base)
    result.valid      := base.valid && !killed
    result.pendingWB  := remaining
    result.needFlush  := base.needFlush || io.writeback
      .zip(hits)
      .map { case (wb, hit) =>
        hit && (wb.bits.exceptionBits.orR || wb.bits.replayInst || wb.bits.flushPipe)
      }
      .reduce(_ || _)
    result.faultFinal := base.faultFinal || io.writeback
      .zip(hits)
      .map { case (wb, hit) => hit && wb.bits.faultFinal }
      .reduce(_ || _)
    result.flushPipe  := base.flushPipe || io.writeback
      .zip(hits)
      .map { case (wb, hit) => hit && wb.bits.flushPipe }
      .reduce(_ || _)
    result.wflags     := base.wflags || io.writeback
      .zip(hits)
      .map { case (wb, hit) => hit && wb.bits.writeFflags }
      .reduce(_ || _)
    result.fflags     := base.fflags | io.writeback
      .zip(hits)
      .map { case (wb, hit) => Mux(hit && wb.bits.writeFflags, wb.bits.fflags, 0.U) }
      .reduce(_ | _)
    result.mmio       := base.mmio || io.writeback
      .zip(hits)
      .map { case (wb, hit) => hit && wb.bits.mmio }
      .reduce(_ || _)
    if (check) {
      when(base.valid && !killed) {
        assert(done <= base.pendingWB, "ROB completion count underflow")
        assert(base.pendingWB <= base.group.numWB, "ROB completion count exceeds declaration")
      }
    }
    for ((wb, port) <- io.writeback.zipWithIndex) {
      when(hits(port)) {
        if (check) {
          assert(wb.bits.robUopIdx < base.enqueuedUops, "completion precedes member admission")
          assert(wb.bits.completionIdx < params.uop.maxWbPerEntry.U, "completion identity out of range")
          when(wb.bits.exceptionBits.orR || wb.bits.replayInst) {
            assert(
              base.retireCount === 1.U,
              "single-offset groups cannot fault or replay multiple architectural instructions",
            )
          }
          when(wb.bits.faultFinal) {
            assert(wb.bits.exceptionBits.orR || wb.bits.replayInst, "final fault requires exception or replay")
            assert(base.allEnqueued, "final fault cannot abandon an undispatched group suffix")
          }
          for (earlier <- 0 until port) {
            val sameTask = io.writeback(earlier).bits.robUopIdx === wb.bits.robUopIdx &&
              io.writeback(earlier).bits.completionIdx === wb.bits.completionIdx
            assert(!(hits(earlier) && sameTask), "duplicate same-cycle ROB completion")
          }
        }
      }
    }
    result
  }
  for (row <- 0 until config.bankEntries) {
    val ptr    = identity(entries(row), row.U(config.rowAddrWidth.W))
    when(entries(row).valid) {
      val rank = (ptr.toUInt - io.head.toUInt)(config.ptrWidth - 1, 0)
      assert(rank < io.occupancy, "valid ROB row outside the contiguous live interval")
    }
    val killed = io.redirect.valid && ptr.needFlush(
      AnsRobPtr.fromUInt(io.redirect.bits.robIdx, config),
      io.redirect.bits.flushItself,
    )
    io.release(row).valid := entries(row).valid && (io.clear(row) || killed)
    io.release(row).bits  := entries(row).ftqPtr
    val allocate = io.writeData.valid && io.writeAddr === row.U
    val next     = complete(Mux(allocate, io.writeData.bits, entries(row)), row.U(config.rowAddrWidth.W), true)
    when(io.clear(row) && !allocate)(next.valid := false.B)
    entries(row) := next
  }
  assert(PopCount(io.readRowOH) === 1.U, "ROB row read address must be one-hot")
  val readRow                                                             = OHToUInt(io.readRowOH)
  val nextRow                                                             = (readRow + 1.U)(config.rowAddrWidth - 1, 0)
  val rawThis                                                             = Mux1H(io.readRowOH, entries)
  val rawNext                                                             = Mux1H(io.readRowOH, entries.drop(1) :+ entries.head)
  def refresh(raw: AnsRobEntry, row: UInt): AnsRobEntry                   = {
    val admitted = Mux(io.writeData.valid && io.writeAddr === row, io.writeData.bits, raw)
    // The consumed mask hides retired slots. Clear is deliberately absent from the read path.
    complete(admitted, row, false)
  }
  val thisData                                                            = refresh(rawThis, readRow)
  val nextData                                                            = refresh(rawNext, nextRow)
  io.readData.fromStored(thisData, identity(thisData, readRow).toUInt)
  io.nextReadData.fromStored(nextData, identity(nextData, nextRow).toUInt)
  io.updateData.fromStored(entries(io.writeAddr), identity(entries(io.writeAddr), io.writeAddr).toUInt)
  io.hasBlockBackward := entries.map(e => e.valid && e.blockBackward).reduce(_ || _)
}
