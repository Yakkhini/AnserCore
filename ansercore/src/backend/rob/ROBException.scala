// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.exu.csr.ExceptionCause
import ansercore.backend.rename.RenameRedirect

class ROBExceptionGenIO(val params: BundleParams, val config: ROBParams) extends Bundle {
  val redirect      = Input(Valid(new RenameRedirect(params)))
  val enq           = Input(Vec(config.renameWidth, Valid(new ROBExceptionInfo(params))))
  val writeback     = Input(config.wbTopology.rawPorts(params))
  val retireBase    = Input(UInt(params.robIndexWidth.W))
  val retiredSlots  = Input(Vec(config.bankCount, Bool()))
  val out           = Output(Valid(new ROBExceptionInfo(params)))
  val headWBEvent   = Output(Bool())
  val headFlushOnly = Output(Bool())
}

/** The commit buffer and the oldest event sample the same admission and completion edge. */
class ROBExceptionGen(val params: BundleParams, val config: ROBParams) extends Module {
  val io      = IO(new ROBExceptionGenIO(params, config))
  val current = RegInit(0.U.asTypeOf(Valid(new ROBExceptionInfo(params))))
  io.out := current

  private val wbCandidates = io.writeback
    .filter { wb =>
      val shape = wb.bits.shape
      shape.fault || shape.replay || shape.flush
    }
    .map { wb =>
      val event           = Wire(Valid(new ROBExceptionInfo(params)))
      val sealedOperation = current.valid && current.bits.faultFinal && current.bits.robIdx === wb.bits.robIdx
      event.valid                 := wb.valid && !sealedOperation && (wb.bits.exceptionBits.orR || wb.bits.replayInst || wb.bits.flushPipe)
      event.bits.robIdx           := wb.bits.robIdx
      event.bits.robUopIdx        := wb.bits.robUopIdx
      event.bits.completionIdx    := wb.bits.completionIdx
      event.bits.faultFinal       := wb.bits.faultFinal
      event.bits.exceptionBits    := wb.bits.exceptionBits
      event.bits.trapValue        := wb.bits.trapValue
      event.bits.tvalIsPCRelative := false.B
      event.bits.replayInst       := wb.bits.replayInst
      event.bits.flushPipe        := wb.bits.flushPipe
      event
    }

  // The live head sees prepared writebacks. ROB checks new admissions separately, since
  // they cannot grant the flush-only exception to non-speculative issue until capture.
  private val headEvents = (Seq(current) ++ wbCandidates).map { event =>
    val hit = event.valid && event.bits.robIdx === io.retireBase
    (hit, hit && (event.bits.exceptionBits.orR || event.bits.replayInst))
  }
  io.headWBEvent := headEvents.tail.map(_._1).foldLeft(false.B)(_ || _)
  io.headFlushOnly := VecInit(headEvents.map(_._1)).asUInt.orR && !VecInit(headEvents.map(_._2)).asUInt.orR

  // Age, within-group priority and cancellation are independent comparisons.
  // Source order breaks ties: current, admissions in program order, then WB ports.
  private val candidates = Seq(current) ++ io.enq ++ wbCandidates
  private val ids        = candidates.map(event => ROBPtr.fromUInt(event.bits.robIdx, config))
  private val base       = ROBPtr.fromUInt(io.retireBase, config)
  private val redirect   = ROBPtr.fromUInt(io.redirect.bits.robIdx, config)
  private val keys       = candidates.map { event =>
    val b        = event.bits
    val fault    = b.exceptionBits.orR
    val priority = Cat(ExceptionCause.rank(b.exceptionBits), b.robUopIdx, b.completionIdx)
    Cat(!fault, Mux(fault, priority, 0.U))
  }
  private val live       = candidates.zip(ids).map { case (event, ptr) =>
    val lineHit = ptr.flag === base.flag && ptr.row === base.row
    val slot    = Mux(lineHit, UIntToOH(ptr.bank, config.bankCount), 0.U)
    val retired = (slot & io.retiredSlots.asUInt).orR
    when(event.valid) {
      val distance = event.bits.robIdx - io.retireBase
      assert(retired === (distance < PopCount(io.retiredSlots)), "retired event outside the ROB prefix")
    }
    val killed  = io.redirect.valid && ptr.needFlush(redirect, io.redirect.bits.flushItself)
    (event.valid && !killed) && !retired
  }

  private val pairs                                         = for {
    i <- candidates.indices
    j <- 0 until i
  } yield {
    val same    = ids(i) === ids(j)
    val iOlder  = ids(i).isBefore(ids(j))
    val preferI = keys(i) < keys(j)
    (i, j, same, iOlder, preferI)
  }
  private val members                                       = candidates.indices.map { i =>
    val older = pairs.collect {
      case (`i`, j, same, iOlder, _) => live(j) && !same && !iOlder
      case (j, `i`, _, jOlder, _)    => live(j) && jOlder
    }
    live(i) && !VecInit(older).asUInt.orR
  }
  private val winners                                       = candidates.indices.map { i =>
    // Members of one identity always retire or flush together. The payload
    // comparison need not wait for either result.
    val better    = pairs.collect {
      case (`i`, j, same, _, preferI) => candidates(j).valid && same && !preferI
      case (j, `i`, same, _, preferJ) => candidates(j).valid && same && preferJ
    }
    val outranked = VecInit(better).asUInt.orR
    members(i) && !outranked
  }
  private def merged(field: ROBExceptionInfo => UInt): UInt =
    VecInit(candidates.zip(members).map { case (e, include) =>
      Mux(include, field(e.bits), 0.U)
    }).reduceTree(_ | _)

  private val present  = VecInit(live).asUInt.orR
  private val winnerOH = VecInit(winners).asUInt
  private val selected = Mux1H(winnerOH, candidates.map(_.bits))
  current.valid              := present
  current.bits               := selected
  current.bits.exceptionBits := merged(_.exceptionBits)
  current.bits.replayInst    := merged(_.replayInst).asBool
  current.bits.flushPipe     := merged(_.flushPipe).asBool
  current.bits.faultFinal    := merged(_.faultFinal).asBool
  assert(PopCount(winnerOH) === present.asUInt, "oldest exception must have exactly one payload")
  for (i <- candidates.indices) {
    when(present) {
      assert(
        members(i) === (live(i) && candidates(i).bits.robIdx === selected.robIdx),
        "exception flags must come from the selected ROB identity",
      )
    }
  }
  private val previousRedirect = RegNext(io.redirect)
  private val previousBase  = RegNext(base)
  private val previousSlots = RegNext(io.retiredSlots)
  when(current.valid) {
    val ptr = ROBPtr.fromUInt(current.bits.robIdx, config)
    assert(
      !previousRedirect.valid || !ptr
        .needFlush(ROBPtr.fromUInt(previousRedirect.bits.robIdx, config), previousRedirect.bits.flushItself),
      "cancelled exception reappeared",
    )
    assert(
      ptr.flag =/= previousBase.flag || ptr.row =/= previousBase.row || !previousSlots(ptr.bank),
      "retired exception reappeared",
    )
  }
}
