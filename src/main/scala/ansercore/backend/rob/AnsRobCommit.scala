package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

class AnsRobCommitIOInternal(val params: BundleParams, val config: AnsRobParams) extends Bundle {
  val lineTag          = Input(UInt((config.rowAddrWidth + 1).W))
  val lineValid        = Input(Bool())
  val consumed         = Input(Vec(config.bankCount, Bool()))
  val retiredSlots     = Output(Vec(config.bankCount, Bool()))
  val pcQuery          = Output(Valid(new ansercore.backend.datapath.AnsRetirePcQuery(params)))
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
  val boundary         = Output(Valid(new AnsRobPendingBoundary(params)))
}

/** Physical-slot prefix first, packed metadata afterwards. Retirement never crosses a bank line. */
class AnsRobCommit(val params: BundleParams, val config: AnsRobParams) extends Module {
  val io                      = IO(new AnsRobCommitIOInternal(params, config))
  val deqPtr                  = RegInit(0.U.asTypeOf(new AnsRobPtr(config)))
  val entries                 = io.candidates
  val identities              = VecInit((0 until config.bankCount).map { slot =>
    Cat(entries(slot).allocFlag, io.lineTag(config.rowAddrWidth - 1, 0), slot.U(config.bankAddrWidth.W))
  })
  val headIdentity            = identities(deqPtr.bank)
  val head                    = entries(deqPtr.bank)
  val lineMatches             = io.lineValid && io.lineTag === Cat(deqPtr.flag, deqPtr.row)
  val woken                   = RegInit(false.B)
  when(!head.valid || !head.isWfi || io.deqCount.orR)(woken := false.B)
    .elsewhen(io.wfiEvent)(woken := true.B)
  val active                  =
    lineMatches && head.valid && headIdentity === deqPtr.toUInt && head.allEnqueued && !io.blocked && !io.criticalError && !io.nonSpecBusy
  val eventMatch              = io.oldestException.valid && io.oldestException.bits.robIdx === headIdentity
  val event                   = io.oldestException.bits
  val fault                   = active && io.candidates(deqPtr.bank).readyForFault && eventMatch && event.exceptionBits.orR
  val replay                  =
    active && io.candidates(deqPtr.bank).readyForFault && eventMatch && event.replayInst && !event.exceptionBits.orR
  val headCanRetire           = !head.needFlush || (eventMatch && !event.exceptionBits.orR && !event.replayInst)
  val wfiBlocked              = head.isWfi && !(woken || io.wfiEvent)
  val single                  = io.interruptPending || head.flushPipe || head.isWfi || head.blockBackward
  io.commits := 0.U.asTypeOf(io.commits)
  io.commits.base := deqPtr.toUInt
  io.commits.isCommit := lineMatches && !io.blocked && !io.criticalError && !io.nonSpecBusy
  val eligible                = (0 until config.bankCount).map { slot =>
    val entry    = entries(slot)
    val isHead   = slot.U === deqPtr.bank
    val boundary = !isHead && (entry.needFlush || entry.isWfi || entry.blockBackward || single)
    entry.valid && entry.allocFlag === deqPtr.flag && io.candidates(slot).normalReady &&
    Mux(isHead, headCanRetire, !entry.needFlush) && !wfiBlocked && !(entry.mmio && io.mmioBusy) && !boundary
  }
  // Parallel prefix: three AND levels for eight slots, instead of an eight-lane recurrence.
  var prefix                  = eligible.zip(io.consumed).map { case (ready, consumed) => ready || consumed }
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
    io.commits.info(lane).fromCommit(entries((deqPtr.bank + lane.U)(config.bankAddrWidth - 1, 0)))
  }
  io.deqPtr := deqPtr
  deqPtr := deqPtr + io.deqCount
  val boundaryAfterRetirement = io.commits.commitValid(0) && (io.interruptPending || head.flushPipe)
  val flushStartRobIdx        = Mux(boundaryAfterRetirement, deqPtr + io.deqCount, deqPtr)
  val selected                = PriorityMux(io.retiredSlots.zipWithIndex.reverse.map { case (v, i) => v -> i.U })
  val anchor                  = Mux(io.deqCount.orR, entries(selected), head)
  io.pcQuery.valid := io.deqCount.orR || fault || replay
  io.pcQuery.bits.ftqPtr := anchor.ftqPtr
  io.pcQuery.bits.ftqOffset := anchor.ftqOffset
  io.pcQuery.bits.robIdx := Mux(io.deqCount.orR, identities(selected), headIdentity)
  io.pcQuery.bits.successor := io.deqCount.orR
  io.pcQuery.bits.isRvc := anchor.lastIsRvc
  io.boundary := 0.U.asTypeOf(io.boundary)
  io.boundary.valid := fault || replay || boundaryAfterRetirement
  val b                       = io.boundary.bits
  b.fault := fault
  b.replay := replay
  b.flushStartRobIdx := flushStartRobIdx.toUInt
  b.tvalIsPcRelative := event.tvalIsPcRelative
  b.cause := ansercore.backend.exu.csr.AnsExceptionCause.code(event.exceptionBits)
  b.trapValue := event.trapValue
  b.ftqPtr := head.ftqPtr
  b.ftqOffset := head.ftqOffset
  b.ftqValid := true.B
}
