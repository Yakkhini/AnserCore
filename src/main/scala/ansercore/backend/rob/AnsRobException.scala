package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.rename.AnsRenameRedirect

class AnsRobExceptionGenIO(val params: BundleParams, val config: AnsRobParams) extends Bundle {
  val redirect  = Input(Valid(new AnsRenameRedirect(params)))
  val enq       = Input(Vec(config.renameWidth, Valid(new AnsRobExceptionInfo(params))))
  val writeback = Input(Vec(config.writebackPorts, Valid(new AnsRobWriteback(params))))
  val retire    = Input(Vec(config.commitWidth, Valid(UInt(params.robIndexWidth.W))))
  val out       = Output(Valid(new AnsRobExceptionInfo(params)))
}

/** Keeps the oldest surviving event. Same-instruction reports merge, independent of port order. */
class AnsRobExceptionGen(val params: BundleParams, val config: AnsRobParams) extends Module {
  val io           = IO(new AnsRobExceptionGenIO(params, config))
  val current      = RegInit(0.U.asTypeOf(Valid(new AnsRobExceptionInfo(params))))
  val wbCandidates = io.writeback.map { wb =>
    val event = Wire(Valid(new AnsRobExceptionInfo(params)))
    event.valid              := wb.valid && (wb.bits.exceptionBits.orR || wb.bits.replayInst || wb.bits.flushPipe)
    event.bits.robIdx        := wb.bits.robIdx
    event.bits.exceptionBits := wb.bits.exceptionBits
    event.bits.trapValue     := wb.bits.trapValue
    event.bits.replayInst    := wb.bits.replayInst
    event.bits.flushPipe     := wb.bits.flushPipe
    event
  }
  val candidates   = Seq(current) ++ io.enq ++ wbCandidates
  val selected     = candidates.foldLeft(0.U.asTypeOf(current)) { (old, candidate) =>
    val next    = WireInit(old)
    val ptr     = AnsRobPtr.fromUInt(candidate.bits.robIdx, config)
    val killed  = io.redirect.valid &&
      ptr.needFlush(AnsRobPtr.fromUInt(io.redirect.bits.robIdx, config), io.redirect.bits.flushItself)
    val retired = io.retire.map(r => r.valid && r.bits === candidate.bits.robIdx).reduce(_ || _)
    val valid   = candidate.valid && !killed && !retired
    when(valid && (!old.valid || ptr.isBefore(AnsRobPtr.fromUInt(old.bits.robIdx, config)))) {
      next := candidate
    }.elsewhen(valid && old.valid && candidate.bits.robIdx === old.bits.robIdx) {
      next.bits.exceptionBits := old.bits.exceptionBits | candidate.bits.exceptionBits
      next.bits.replayInst    := old.bits.replayInst || candidate.bits.replayInst
      next.bits.flushPipe     := old.bits.flushPipe || candidate.bits.flushPipe
      when(candidate.bits.exceptionBits.orR)(next.bits.trapValue := candidate.bits.trapValue)
    }
    next
  }
  current := selected
  io.out := current
}
