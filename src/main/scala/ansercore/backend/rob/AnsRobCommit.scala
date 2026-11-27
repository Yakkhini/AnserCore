package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

class AnsRobCommitIOInternal(val params: BundleParams, val config: AnsRobParams) extends Bundle {
  val candidates       = Input(Vec(config.commitWidth, new AnsRobEntry(params)))
  val blocked          = Input(Bool())
  val mmioBusy         = Input(Bool())
  val interruptPending = Input(Bool())
  val hasWaitForward   = Input(Bool())
  val wfiEvent         = Input(Bool())
  val criticalError    = Input(Bool())
  val trapTarget       = Input(UInt(params.pcWidth.W))
  val oldestException  = Input(Valid(new AnsRobExceptionInfo(params)))
  val commits          = Output(new AnsRobCommitIO(params, config))
  val deqPtr           = Output(new AnsRobPtr(config))
  val deqCount         = Output(UInt(config.commitCountWidth.W))
  val flush            = Output(Valid(new AnsRobFlushInfo(params)))
  val exception        = Output(Valid(new ExceptionInfo(params)))
}

/** Retirement is a completed prefix. Exceptional boundaries are handled only at its head. */
class AnsRobCommit(val params: BundleParams, val config: AnsRobParams) extends Module {
  val io     = IO(new AnsRobCommitIOInternal(params, config))
  val deqPtr = RegInit(0.U.asTypeOf(new AnsRobPtr(config)))
  val head   = io.candidates.head
  val woken  = RegInit(false.B)
  when(!head.valid || !head.isWfi || io.deqCount.orR)(woken := false.B)
    .elsewhen(io.wfiEvent)(woken := true.B)

  val active     = head.valid && head.robIdx === deqPtr.asUInt && head.allEnqueued &&
    !io.blocked && !io.criticalError
  val fault      = head.exceptionBits.orR
  val replay     = head.replayInst && !fault
  val interrupt  = io.interruptPending && head.interruptSafe && !io.hasWaitForward && !fault && !replay
  val trap       = active && (fault || replay || interrupt)
  val wfiBlocked = head.isWfi && !(woken || io.wfiEvent)
  val flushAfter = active && head.isWritebacked && head.flushPipe &&
    !trap && !wfiBlocked && !(head.mmio && io.mmioBusy)

  io.commits          := 0.U.asTypeOf(io.commits)
  io.commits.isCommit := !io.blocked && !io.criticalError
  for (lane <- 0 until config.commitWidth) {
    val entry    = io.candidates(lane)
    val previous = if (lane == 0) true.B else io.commits.commitValid(lane - 1)
    val boundary = if (lane == 0) false.B else entry.needFlush || entry.isWfi || entry.blockBackward
    io.commits.commitValid(lane) := io.commits.isCommit && previous && entry.valid &&
      entry.robIdx === (deqPtr + lane.U).asUInt && entry.isWritebacked &&
      !trap && !wfiBlocked && !(entry.mmio && io.mmioBusy) &&
      !boundary && ((lane == 0).B || !flushAfter)
    io.commits.info(lane).fromEntry(entry)
  }
  io.deqCount         := PopCount(io.commits.commitValid)
  io.deqPtr           := deqPtr
  deqPtr              := deqPtr + io.deqCount

  io.flush                  := 0.U.asTypeOf(io.flush)
  io.flush.valid            := trap || flushAfter
  io.flush.bits.robIdx      := head.robIdx
  io.flush.bits.ftqPtr      := head.ftqPtr
  io.flush.bits.ftqOffset   := Mux(trap, head.firstFtqOffset, head.ftqOffset)
  io.flush.bits.target      := Mux(
    fault || interrupt,
    io.trapTarget,
    Mux(replay, head.pc, Mux(head.flushTarget.valid, head.flushTarget.bits, head.nextPc)),
  )
  io.flush.bits.flushItself := trap
  io.flush.bits.replayInst  := replay
  io.flush.bits.isInterrupt := interrupt

  io.exception                    := 0.U.asTypeOf(io.exception)
  io.exception.valid              := active && (fault || interrupt)
  io.exception.bits.pc            := head.pc
  io.exception.bits.instr         := head.instr
  io.exception.bits.commitType    := head.commitType
  io.exception.bits.exceptionBits := head.exceptionBits
  io.exception.bits.causeAddress  := head.trapValue
  when(
    io.oldestException.valid && io.oldestException.bits.robIdx === head.robIdx &&
      io.oldestException.bits.exceptionBits.orR && io.oldestException.bits.exceptionBits === head.exceptionBits
  ) {
    io.exception.bits.causeAddress := io.oldestException.bits.trapValue
  }
  io.exception.bits.isInterrupt   := interrupt
  io.exception.bits.isMemory      := head.isMemory
  io.exception.bits.wasRedirected := io.exception.valid
  // Use the backend bitmap; these positions are not mcause values.
  io.exception.bits.isBreakpoint  := head.exceptionBits(ExceptionBits.breakpoint)
  io.exception.bits.isFetchFault  := head.exceptionBits(ExceptionBits.fetchMisaligned) ||
    head.exceptionBits(ExceptionBits.fetchAccessFault) || head.exceptionBits(ExceptionBits.fetchPageFault)
}
