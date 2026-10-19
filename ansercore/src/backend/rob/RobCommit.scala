// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

class RobCommitIOInternal(val params: BundleParams, val config: RobParams) extends Bundle {
  val lineTag          = Input(UInt((config.rowAddrWidth + 1).W))
  val lineValid        = Input(Bool())
  val consumed         = Input(Vec(config.bankCount, Bool()))
  val retiredSlots     = Output(Vec(config.bankCount, Bool()))
  val pcQuery          = Output(Valid(new ansercore.backend.datapath.RetirePcQuery(params)))
  val candidates       = Input(Vec(config.bankCount, new RobCommitEntry(params)))
  val blocked          = Input(Bool())
  val nonSpecBusy      = Input(Bool())
  val mmioBusy         = Input(Bool())
  val interruptPending = Input(Bool())
  val wfiEvent         = Input(Bool())
  val criticalError    = Input(Bool())
  val oldestException  = Input(Valid(new RobExceptionInfo(params)))
  val commits          = Output(new RobCommitIO(params, config))
  val nextHead         = Output(new RobPtr(config))
  val deqPtr           = Output(new RobPtr(config))
  val deqCount         = Output(UInt(config.commitCountWidth.W))
  val boundary         = Output(Valid(new RobPendingBoundary(params)))
}

/** Physical-slot prefix first, packed metadata afterwards. Retirement never crosses a bank line. */
class RobCommit(val params: BundleParams, val config: RobParams) extends Module {
  val io          = IO(new RobCommitIOInternal(params, config))
  val deqPtr      = RegInit(0.U.asTypeOf(new RobPtr(config)))
  val entries     = io.candidates
  val head        = entries(deqPtr.bank)
  val lineMatches = io.lineValid && io.lineTag === Cat(deqPtr.flag, deqPtr.row)
  val woken       = RegInit(false.B)
  when(!head.valid || !head.isWfi || io.deqCount.orR)(woken := false.B)
    .elsewhen(io.wfiEvent)(woken := true.B)
  val active      =
    lineMatches && head.valid && head.allocFlag === deqPtr.flag && head.allEnqueued && !io.blocked && !io.criticalError && !io.nonSpecBusy
  val eventMatch  = io.oldestException.valid && io.oldestException.bits.robIdx === deqPtr.toUInt
  val event       = io.oldestException.bits
  val fault       = active && io.candidates(deqPtr.bank).readyForFault && eventMatch && event.exceptionBits.orR
  val replay      =
    active && io.candidates(deqPtr.bank).readyForFault && eventMatch && event.replayInst && !event.exceptionBits.orR
  val headOH      = UIntToOH(deqPtr.bank, config.bankCount)
  def headFlag(f: RobCommitEntry => Bool): Bool = Mux1H(headOH, entries.map(f))
  val headCanRetire                             = !headFlag(_.needFlush) || (eventMatch && !event.exceptionBits.orR && !event.replayInst)
  val wfiBlocked                                = headFlag(_.isWfi) && !(woken || io.wfiEvent)
  val single                                    = io.interruptPending || headFlag(e => e.flushPipe || e.isWfi || e.blockBackward)
  io.commits := 0.U.asTypeOf(io.commits)
  io.commits.base := deqPtr.toUInt
  io.commits.isCommit := lineMatches && !io.blocked && !io.criticalError && !io.nonSpecBusy
  // Resolve the exceptions to normal retirement once, in parallel with the
  // per-bank prefix. The head's restrictions apply to the entire line.
  val permit                                    = io.commits.isCommit && headCanRetire && !wfiBlocked
  val eligible                                  = (0 until config.bankCount).map { slot =>
    val entry    = entries(slot)
    val ordinary = !entry.needFlush && !entry.isWfi && !entry.blockBackward
    entry.valid && entry.allocFlag === deqPtr.flag && entry.normalReady &&
    (headOH(slot) || ordinary) && !(entry.mmio && io.mmioBusy)
  }
  // Parallel prefix: three AND levels for eight slots, instead of an eight-lane recurrence.
  var prefix                                    = eligible.zip(io.consumed).map { case (ready, consumed) => ready || consumed }
  for (level <- 0 until log2Ceil(config.bankCount)) {
    val previous = prefix
    val distance = 1 << level
    prefix = previous.indices.map(i => if (i < distance) previous(i) else previous(i) && previous(i - distance))
  }
  for (slot <- 0 until config.bankCount) {
    val inWidth = slot.U >= deqPtr.bank && deqPtr.bank >= math.max(0, slot + 1 - config.commitWidth).U
    io.retiredSlots(slot) := permit && !io.consumed(slot) && inWidth && prefix(slot) && (!single || headOH(slot))
  }
  // Rotate the thermometer once. Only the final physical slot can cross a line.
  val last                                      = io.retiredSlots.indices.map { i =>
    io.retiredSlots(i) && (if (i == config.bankCount - 1) true.B else !io.retiredSlots(i + 1))
  }
  val any                                       = io.retiredSlots.asUInt.orR
  io.deqPtr := deqPtr
  val after                                     = last.indices.map(i => deqPtr.lineHeadPtr + (i + 1).U)
  io.nextHead := Mux(any, Mux1H(last, after), deqPtr)
  deqPtr := io.nextHead
  val counts                                    = last.indices.map(i => (i + 1).U((config.bankAddrWidth + 1).W) - deqPtr.bank)
  io.deqCount := Mux1H(last, counts)
  assert(io.deqCount === PopCount(io.retiredSlots), "retirement skipped a physical slot")
  assert(!any || Mux1H(last, after) === (deqPtr + io.deqCount), "retirement lost the line boundary")
  for (lane <- 0 until config.commitWidth) {
    val bank = (deqPtr.bank + lane.U)(config.bankAddrWidth - 1, 0)
    io.commits.commitValid(lane) := io.retiredSlots(bank)
    io.commits.info(lane).fromCommit(entries(bank))
    assert(io.commits.commitValid(lane) === (lane.U < io.deqCount), "retirement must form a prefix")
  }
  // A fault or replay retains the head. Interrupt and flush boundaries retire only the head.
  val boundaryAfterRetirement                   = io.retiredSlots.asUInt.orR && (io.interruptPending || head.flushPipe)
  val flushStartRobIdx                          = Mux(boundaryAfterRetirement, deqPtr.next, deqPtr)
  io.pcQuery.valid := boundaryAfterRetirement || fault || replay
  io.pcQuery.bits.ftqPtr := head.ftqPtr
  io.pcQuery.bits.ftqOffset := head.ftqOffset
  io.pcQuery.bits.robIdx := deqPtr.toUInt
  io.pcQuery.bits.successor := boundaryAfterRetirement
  io.pcQuery.bits.isRvc := head.lastIsRvc
  when(io.pcQuery.valid) {
    assert(active && !io.consumed(deqPtr.bank), "PC lookup requires a live retirement head")
    assert(io.deqCount === boundaryAfterRetirement.asUInt, "PC lookup crossed a retirement boundary")
    assert(io.retiredSlots(deqPtr.bank) === boundaryAfterRetirement, "PC lookup missed its retirement head")
  }
  io.boundary := 0.U.asTypeOf(io.boundary)
  io.boundary.valid := fault || replay || boundaryAfterRetirement
  val b                                         = io.boundary.bits
  b.fault := fault
  b.replay := replay
  b.flushStartRobIdx := flushStartRobIdx.toUInt
  // An interrupt or flush may observe an unrelated (or invalid) event payload.
  b.tvalIsPcRelative := fault && event.tvalIsPcRelative
  b.cause := ansercore.backend.exu.csr.ExceptionCause.code(event.exceptionBits)
  b.trapValue := event.trapValue
  b.ftqPtr := head.ftqPtr
  b.ftqOffset := head.ftqOffset
  b.ftqValid := true.B
}
