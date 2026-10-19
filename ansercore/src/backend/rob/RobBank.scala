// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.rename.RenameRedirect

class RobBankIO(val params: BundleParams, val config: RobParams) extends Bundle {
  val head             = Input(new RobPtr(config))
  val occupancy        = Input(UInt(config.occupancyWidth.W))
  val readRowOH        = Input(UInt(config.bankEntries.W))
  val readData         = Output(new RobEntryView(params))
  val nextReadData     = Output(new RobEntryView(params))
  val walkDestSize     = Output(UInt(params.uop.archDestCountWidth.W))
  val nextWalkDestSize = Output(UInt(params.uop.archDestCountWidth.W))
  val commitData       = Output(new RobCommitEntry(params))
  val nextCommitData   = Output(new RobCommitEntry(params))
  val writeAddr        = Input(UInt(config.rowAddrWidth.W))
  // A new group supplies initial values. A continuation supplies the cumulative
  // member count, this beat's destination count and additional sticky flags.
  val writeData        = Input(Valid(new RobEntry(params)))
  val updateData       = Output(new RobEntryView(params))
  val clear            = Input(Vec(config.bankEntries, Bool()))
  val writeback        = Input(config.wbTopology.preparedPorts(params))
  val redirect         = Input(Valid(new RenameRedirect(params)))
  val hasBlockBackward = Output(Bool())
}

/** Two parallel row reads. Selected-row bypass and array writes share the same merge function. */
class RobBank(val params: BundleParams, val config: RobParams, val bankIndex: Int = 0) extends Module {
  val io                                                                          = IO(new RobBankIO(params, config))
  val entries                                                                     = RegInit(VecInit(Seq.fill(config.bankEntries)(0.U.asTypeOf(new RobEntry(params)))))
  def identity(entry: RobEntry, row: UInt): RobPtr                                = {
    val slot = Cat(row, bankIndex.U(config.bankAddrWidth.W))
    RobPtr(entry.allocFlag, slot, config)
  }
  private val wbPointers                                                          = io.writeback.map(w => RobPtr.fromUInt(w.bits.robIdx, config))
  private val wbBankHits                                                          = io.writeback.zip(wbPointers).map { case (w, p) => w.valid && p.bank === bankIndex.U }
  private def update(base: RobEntry, row: UInt, check: Boolean): (RobEntry, Bool) = {
    val write                                            = io.writeData.valid && io.writeAddr === row
    val incoming                                         = io.writeData.bits
    val start                                            = write && !base.valid
    val append                                           = write && base.valid
    val admittedUops                                     = Mux(write, incoming.enqueuedUops, base.enqueuedUops)
    val killed                                           = io.redirect.valid && RobPtr
      .fromUInt(identity(base, row).toUInt, config)
      .needFlush(RobPtr.fromUInt(io.redirect.bits.robIdx, config), io.redirect.bits.flushItself)
    // A final fault seals the operation; residual cancellable work is discarded by redirect.
    val accepts                                          = base.valid && !killed && !base.faultFinal
    val matches                                          = io.writeback.indices.map { i =>
      wbBankHits(i) && wbPointers(i).row === row && wbPointers(i).flag === base.allocFlag
    }
    val hits                                             = matches.map(_ && accepts)
    def anyHit(flag: RobPreparedWriteback => Bool): Bool =
      accepts && VecInit(io.writeback.zip(matches).map { case (w, hit) => hit && flag(w.bits) }).asUInt.orR

    // Every peer carries the same total. OR the masked totals once, including simultaneous reports.
    val done   = VecInit(io.writeback.zip(hits).map { case (w, hit) =>
      Mux(hit, w.bits.completedCount, 0.U(params.uop.wbCountWidth.W))
    }).reduceTree(_ | _)
    // Writeback only targets live rows, so pending work and newly accepted
    // members can be updated independently. A fresh allocation wins at the end.
    val result = WireInit(base)
    result.valid      := base.valid && !killed
    result.pendingWB  := base.pendingWB -& done
    result.faultFinal := base.faultFinal || anyHit(_.faultFinal)
    result.wflags     := base.wflags || anyHit(_.writeFflags)
    result.fflags     := base.fflags | VecInit(io.writeback.zip(hits).map { case (w, hit) =>
      Mux(hit && w.bits.writeFflags, w.bits.fflags, 0.U)
    }).reduceTree(_ | _)
    result.mmio       := base.mmio || anyHit(_.mmio)
    when(append) {
      result.enqueuedUops  := incoming.enqueuedUops
      result.realDestSize  := base.realDestSize + incoming.realDestSize
      result.ftqPtr        := incoming.ftqPtr
      result.ftqOffset     := incoming.ftqOffset
      result.lastIsRvc     := incoming.lastIsRvc
      result.commitType    := incoming.commitType
      result.isWfi         := incoming.isWfi
      result.fpWen         := base.fpWen || incoming.fpWen
      result.blockBackward := base.blockBackward || incoming.blockBackward
    }
    result.needFlush  := base.needFlush || (append && incoming.needFlush) ||
      anyHit(w => w.exceptionBits.orR || w.replayInst || w.flushPipe)
    result.flushPipe  := base.flushPipe || (append && incoming.flushPipe) || anyHit(_.flushPipe)
    if (check) {
      when(write) {
        assert(!io.redirect.valid, "ROB admission coincided with redirect")
        assert(!base.valid || base.allocFlag === incoming.allocFlag, "ROB bank generation mismatch")
      }
      when(start) {
        assert(!VecInit(matches).asUInt.orR, "fresh ROB entry already had a live completion")
      }
      when(base.valid && !killed) {
        assert(done <= base.pendingWB, "ROB completion count underflow")
        assert(base.pendingWB <= base.group.numWB, "ROB completion count exceeds declaration")
      }
    }
    for ((wb, port) <- io.writeback.zipWithIndex) {
      when(hits(port)) {
        if (check) {
          when(io.redirect.valid) {
            val target = RobPtr.fromUInt(io.redirect.bits.robIdx, config)
            assert(
              !wbPointers(port).needFlush(target, io.redirect.bits.flushItself),
              "cancelled completion changed a live row",
            )
          }
          assert(wb.bits.robUopIdx < admittedUops, "completion precedes member admission")
          assert(wb.bits.completionIdx < params.uop.maxWbPerEntry.U, "completion identity out of range")
          when(wb.bits.exceptionBits.orR || wb.bits.replayInst) {
            assert(
              base.retireCount === 1.U,
              "single-offset groups cannot fault or replay multiple architectural instructions",
            )
          }
          when(wb.bits.faultFinal) {
            assert(wb.bits.exceptionBits.orR || wb.bits.replayInst, "final fault requires exception or replay")
            assert(admittedUops === base.numUops, "final fault cannot abandon an undispatched group suffix")
          }
          for (earlier <- 0 until port) {
            val sameTask = io.writeback(earlier).bits.robUopIdx === wb.bits.robUopIdx &&
              io.writeback(earlier).bits.completionIdx === wb.bits.completionIdx
            assert(!(hits(earlier) && sameTask), "duplicate same-cycle ROB completion")
          }
        }
      }
    }
    val noPending = Mux(start, incoming.pendingWB === 0.U, base.pendingWB === done)
    (Mux(start, incoming, result), noPending)
  }
  for (row <- 0 until config.bankEntries) {
    val ptr       = identity(entries(row), row.U(config.rowAddrWidth.W))
    when(entries(row).valid) {
      val rank = (ptr.toUInt - io.head.toUInt)(config.ptrWidth - 1, 0)
      assert(rank < io.occupancy, "valid ROB row outside the contiguous live interval")
    }
    val allocate  = io.writeData.valid && io.writeAddr === row.U
    val next      = WireInit(update(entries(row), row.U(config.rowAddrWidth.W), true)._1)
    when(io.clear(row) && !allocate)(next.valid  := false.B)
    entries(row) := next
    // An invalid row cannot block Dispatch. Clear the flag on the same
    // edge as the row, so the grant only needs an OR of barrier bits.
    when(!next.valid)(entries(row).blockBackward := false.B)
  }
  assert(PopCount(io.readRowOH) === 1.U, "ROB row read address must be one-hot")
  val readRow                                                                     = OHToUInt(io.readRowOH)
  val nextRow                                                                     = (readRow + 1.U)(config.rowAddrWidth - 1, 0)
  val rawThis                                                                     = Mux1H(io.readRowOH, entries)
  val rawNext                                                                     = Mux1H(io.readRowOH, entries.drop(1) :+ entries.head)
  def refresh(raw: RobEntry, row: UInt): (RobEntry, RobCommitEntry)               = {
    // The consumed mask hides retired slots. Clear is deliberately absent from the read path.
    val (updated, noPending) = update(raw, row, false)
    val commit               = Wire(new RobCommitEntry(params))
    commit.fromStored(updated)
    // Compare the old debt and the same-cycle total in parallel with the admission bypass.
    val hit                  = io.writeData.valid && io.writeAddr === row
    val allEnqueued          = Mux(hit, io.writeData.bits.allEnqueued, raw.allEnqueued)
    commit.allEnqueued   := allEnqueued
    commit.normalReady   := allEnqueued && noPending
    commit.readyForFault := allEnqueued && (updated.faultFinal || noPending)
    (updated, commit)
  }
  val (thisData, thisCommit)                                                      = refresh(rawThis, readRow)
  val (nextData, nextCommit)                                                      = refresh(rawNext, nextRow)
  // Recovery never admits new members. WB cannot change the number of destinations.
  io.walkDestSize     := rawThis.realDestSize
  io.nextWalkDestSize := rawNext.realDestSize
  io.commitData       := thisCommit
  io.nextCommitData   := nextCommit
  io.readData.fromStored(thisData, identity(thisData, readRow).toUInt)
  io.nextReadData.fromStored(nextData, identity(nextData, nextRow).toUInt)
  io.updateData.fromStored(entries(io.writeAddr), identity(entries(io.writeAddr), io.writeAddr).toUInt)
  io.hasBlockBackward := entries.map(_.blockBackward).reduce(_ || _)
  assert(entries.map(e => e.valid || !e.blockBackward).reduce(_ && _), "invalid ROB entry blocks dispatch")
}
