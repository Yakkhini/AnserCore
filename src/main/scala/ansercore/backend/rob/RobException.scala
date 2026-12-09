package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.rename.RenameRedirect

class RobExceptionGenIO(val params: BundleParams, val config: RobParams) extends Bundle {
  val redirect    = Input(Valid(new RenameRedirect(params)))
  val enq         = Input(Vec(config.renameWidth, Valid(new RobExceptionInfo(params))))
  val writeback   = Input(
    MixedVec(
      config.wbTopology.sources
        .map(_.shape)
        .map(s => Valid(new RobWriteback(params, s)))
    )
  )
  val retireBase  = Input(UInt(params.robIndexWidth.W))
  val retireCount = Input(UInt(config.commitCountWidth.W))
  val out         = Output(Valid(new RobExceptionInfo(params)))
}

/** Keeps the oldest surviving event. Same-instruction reports merge, independent of port order. */
class RobExceptionGen(val params: BundleParams, val config: RobParams) extends Module {
  val io                                                                       = IO(new RobExceptionGenIO(params, config))
  val current                                                                  = RegInit(0.U.asTypeOf(Valid(new RobExceptionInfo(params))))
  val wbCandidates                                                             = io.writeback.map { wb =>
    val event           = Wire(Valid(new RobExceptionInfo(params)))
    val sealedOperation = current.valid && current.bits.faultFinal && current.bits.robIdx === wb.bits.robIdx
    event.valid                 := wb.valid && !sealedOperation && (wb.bits.exceptionBits.orR || wb.bits.replayInst || wb.bits.flushPipe)
    event.bits.robIdx           := wb.bits.robIdx
    event.bits.robUopIdx        := wb.bits.robUopIdx
    event.bits.completionIdx    := wb.bits.completionIdx
    event.bits.faultFinal       := wb.bits.faultFinal
    event.bits.exceptionBits    := wb.bits.exceptionBits
    event.bits.trapValue        := wb.bits.trapValue
    event.bits.tvalIsPcRelative := false.B
    event.bits.replayInst       := wb.bits.replayInst
    event.bits.flushPipe        := wb.bits.flushPipe
    event
  }
  def select(candidates: Seq[Valid[RobExceptionInfo]], filterRetired: Boolean) =
    candidates.foldLeft(0.U.asTypeOf(current)) { (old, candidate) =>
      val next    = WireInit(old)
      val ptr     = RobPtr.fromUInt(candidate.bits.robIdx, config)
      val killed  = io.redirect.valid &&
        ptr.needFlush(RobPtr.fromUInt(io.redirect.bits.robIdx, config), io.redirect.bits.flushItself)
      val retired = (candidate.bits.robIdx - io.retireBase)(params.robIndexWidth - 1, 0) < io.retireCount
      val valid   = candidate.valid && !killed && (if (filterRetired) !retired else true.B)
      when(valid && (!old.valid || ptr.isBefore(RobPtr.fromUInt(old.bits.robIdx, config)))) {
        next := candidate
      }.elsewhen(valid && old.valid && candidate.bits.robIdx === old.bits.robIdx) {
        next.bits.exceptionBits := old.bits.exceptionBits | candidate.bits.exceptionBits
        next.bits.replayInst    := old.bits.replayInst || candidate.bits.replayInst
        next.bits.flushPipe     := old.bits.flushPipe || candidate.bits.flushPipe
        next.bits.faultFinal    := old.bits.faultFinal || candidate.bits.faultFinal
        when(
          RobFaultSelection.prefer(
            candidate.bits.exceptionBits,
            candidate.bits.robUopIdx,
            candidate.bits.completionIdx,
            old.bits.exceptionBits,
            old.bits.robUopIdx,
            old.bits.completionIdx,
          )
        ) {
          next.bits.trapValue        := candidate.bits.trapValue
          next.bits.tvalIsPcRelative := candidate.bits.tvalIsPcRelative
          next.bits.robUopIdx        := candidate.bits.robUopIdx
          next.bits.completionIdx    := candidate.bits.completionIdx
        }
      }
      next
    }
  current := select(Seq(current) ++ io.enq ++ wbCandidates, true)
  io.out := select(Seq(current) ++ wbCandidates, false)
}
