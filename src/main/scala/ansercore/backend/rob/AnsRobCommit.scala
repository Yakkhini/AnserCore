package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

class AnsRobCommitIOInternal(val params: BundleParams, val config: AnsRobParams) extends Bundle {
  val target           = Input(UInt(params.pcWidth.W))
  val targetSlot       = Output(UInt(5.W))
  val lineTag          = Input(UInt((config.rowAddrWidth + 1).W))
  val lineValid        = Input(Bool())
  val consumed         = Input(Vec(config.bankCount, Bool()))
  val retiredSlots     = Output(Vec(config.bankCount, Bool()))
  val pcQuery          = Output(Valid(new ansercore.backend.datapath.AnsPcAnchor(params)))
  val pcSequential     = Output(Bool())
  val pcIsRvc          = Output(Bool())
  val pcOverride       = Output(Valid(UInt(params.pcWidth.W)))
  val candidates       = Input(Vec(config.bankCount, new AnsRobCommitEntry(params)))
  val blocked          = Input(Bool())
  val nonSpecBusy      = Input(Bool())
  val mmioBusy         = Input(Bool())
  val interruptPending = Input(Bool())
  val wfiEvent         = Input(Bool())
  val criticalError    = Input(Bool())
  val oldestException  = Input(Valid(new AnsRobExceptionInfo(params)))
  val commits          = Output(new AnsRobCommitIO(params, config))
  val deqPtr           = Output(new AnsRobPtr(config))
  val deqCount         = Output(UInt(config.commitCountWidth.W))
  val boundary         = Output(Valid(new AnsRobBoundaryInfo(params)))
}

/** Physical-slot prefix first, packed metadata afterwards. Retirement never crosses a bank line. */
class AnsRobCommit(val params: BundleParams, val config: AnsRobParams) extends Module {
  val io = IO(new AnsRobCommitIOInternal(params, config))
  val deqPtr = RegInit(0.U.asTypeOf(new AnsRobPtr(config)))
  val entries = Wire(Vec(config.bankCount, new AnsRobEntryView(params)))
  for (slot <- 0 until config.bankCount) {
    val entry = io.candidates(slot)
    entries(slot).fromStored(
      entry,
      Cat(entry.allocFlag, io.lineTag(config.rowAddrWidth - 1, 0), slot.U(config.bankAddrWidth.W)),
    )
  }
  val head = entries(deqPtr.bank)
  val lineMatches = io.lineValid && io.lineTag === Cat(deqPtr.flag, deqPtr.row)
  val woken = RegInit(false.B)
  when(!head.valid || !head.isWfi || io.deqCount.orR)(woken := false.B)
    .elsewhen(io.wfiEvent)(woken := true.B)
  val active =
    lineMatches && head.valid && head.robIdx === deqPtr.toUInt && head.allEnqueued && !io.blocked && !io.criticalError && !io.nonSpecBusy
  val eventMatch = io.oldestException.valid && io.oldestException.bits.robIdx === head.robIdx
  val event = io.oldestException.bits
  val fault = active && io.candidates(deqPtr.bank).readyForFault && eventMatch && event.exceptionBits.orR
  val replay =
    active && io.candidates(deqPtr.bank).readyForFault && eventMatch && event.replayInst && !event.exceptionBits.orR
  val headCanRetire = !head.needFlush || (eventMatch && !event.exceptionBits.orR && !event.replayInst)
  val wfiBlocked = head.isWfi && !(woken || io.wfiEvent)
  val single = io.interruptPending || head.flushPipe || head.isWfi || head.blockBackward
  io.commits := 0.U.asTypeOf(io.commits)
  io.commits.base := deqPtr.toUInt
  io.commits.isCommit := lineMatches && !io.blocked && !io.criticalError && !io.nonSpecBusy
  val eligible = (0 until config.bankCount).map { slot =>
    val entry    = entries(slot)
    val isHead   = slot.U === deqPtr.bank
    val boundary = !isHead && (entry.needFlush || entry.isWfi || entry.blockBackward || single)
    entry.valid && entry.allocFlag === deqPtr.flag && io.candidates(slot).normalReady &&
    Mux(isHead, headCanRetire, !entry.needFlush) && !wfiBlocked && !(entry.mmio && io.mmioBusy) && !boundary
  }
  // Parallel prefix: three AND levels for eight slots, instead of an eight-lane recurrence.
  var prefix = eligible.zip(io.consumed).map { case (ready, consumed) => ready || consumed }
  for (level <- 0 until log2Ceil(config.bankCount)) {
    val previous = prefix
    val distance = 1 << level
    prefix = previous.indices.map(i => if (i < distance) previous(i) else previous(i) && previous(i - distance))
  }
  for (slot <- 0 until config.bankCount) {
    val inWidth = slot.U >= deqPtr.bank && slot.U < (deqPtr.bank +& config.commitWidth.U)
    io.retiredSlots(slot) := io.commits.isCommit && !io.consumed(slot) && inWidth && prefix(slot)
  }
  io.deqCount := PopCount(io.retiredSlots)
  for (lane <- 0 until config.commitWidth) {
    io.commits.commitValid(lane) := lane.U < io.deqCount
    io.commits.info(lane).fromEntry(entries((deqPtr.bank + lane.U)(config.bankAddrWidth - 1, 0)))
  }
  io.deqPtr := deqPtr
  deqPtr := deqPtr + io.deqCount
  val after = io.commits.commitValid(0) && (io.interruptPending || head.flushPipe)
  val cut = Mux(after, deqPtr + io.deqCount, deqPtr)
  val selected = PriorityMux(io.retiredSlots.zipWithIndex.reverse.map { case (v, i) => v -> i.U })
  val anchor = Mux(io.deqCount.orR, entries(selected), head)
  io.pcQuery.valid := io.deqCount.orR || fault || replay
  io.pcQuery.bits.ftqPtr := anchor.ftqPtr
  io.pcQuery.bits.ftqOffset := anchor.ftqOffset
  io.pcSequential := io.deqCount.orR
  io.pcIsRvc := anchor.lastIsRvc
  io.pcOverride.valid := io.deqCount.orR && anchor.targetSlot.valid
  io.targetSlot := anchor.targetSlot.bits
  io.pcOverride.bits := io.target
  io.boundary := 0.U.asTypeOf(io.boundary)
  io.boundary.valid := fault || replay || after
  val b = io.boundary.bits
  b.fault := fault
  b.replay := replay
  b.cut := cut.toUInt
  b.pc        := 0.U // filled by the synchronous PC service before capture
  b.cause     := ansercore.backend.exu.csr.AnsExceptionCause.code(event.exceptionBits)
  b.trapValue := event.trapValue
  b.ftqPtr    := head.ftqPtr
  b.ftqOffset := head.ftqOffset
  b.ftqValid  := true.B
}
