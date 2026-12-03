/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.prefetch

import chisel3._
import chisel3.util._

/** Best-offset learning phase: one candidate per eligible access, two-cycle recent-request feedback, strict
  * greater-score winner/tie retention, and round/score limits.
  */
class OffsetScoreTable(addrBits: Int, params: BOPParameters = BOPParameters()) extends Module {
  val io             = IO(new Bundle {
    val train           = Flipped(Decoupled(UInt(addrBits.W)))
    val test            = Decoupled(new TestOffsetReq(addrBits, params))
    val result          = Flipped(Valid(new TestOffsetResp(params)))
    val prefetchOffset  = Output(SInt(params.offsetBits.W))
    val prefetchDisable = Output(Bool())
    val phaseEnd        = Output(Bool())
    val phaseOffset     = Output(SInt(params.offsetBits.W))
    val phaseScore      = Output(UInt(params.scoreBits.W))
  })
  val learning       = RegInit(false.B)
  val scores         = RegInit(VecInit(Seq.fill(params.offsetList.size)(0.U(params.scoreBits.W))))
  val ptr            = RegInit(0.U(params.ptrBits.W))
  val round          = RegInit(0.U(params.roundBits.W))
  val bestOffset     = RegInit(2.S(params.offsetBits.W))
  val bestScore      = RegInit(0.U(params.scoreBits.W))
  val offset         = RegInit(2.S(params.offsetBits.W))
  val disable        = RegInit(false.B)
  val offsets        = VecInit(params.offsetList.map(_.S(params.offsetBits.W)))
  val hit            = io.result.valid && io.result.bits.hit
  val resultPtr      = io.result.bits.ptr
  val oldScore       = scores(resultPtr)
  val newScore       = Mux(oldScore === params.scoreMax.U, oldScore, oldScore + 1.U)
  val renew          = hit && newScore > bestScore
  val nextBestOffset = Mux(renew, offsets(resultPtr), bestOffset)
  val nextBestScore  = Mux(renew, newScore, bestScore)
  val finished       = learning && (round >= params.roundMax.U || hit && newScore >= params.scoreMax.U)

  when(!learning) {
    scores.foreach(_ := 0.U)
    ptr       := 0.U
    round     := 0.U
    offset    := bestOffset
    disable   := bestScore < params.badScore.U
    bestScore := 0.U
    learning  := true.B
  }.otherwise {
    when(io.test.fire) {
      val last = ptr === (params.offsetList.size - 1).U
      ptr   := Mux(last, 0.U, ptr + 1.U)
      round := Mux(last, round + 1.U, round)
    }
    when(hit) {
      scores(resultPtr) := newScore
      bestOffset        := nextBestOffset
      bestScore         := nextBestScore
    }
    when(finished)(learning := false.B)
  }
  io.test.valid        := learning && io.train.valid
  io.test.bits.address := io.train.bits
  io.test.bits.ptr     := ptr
  io.test.bits.offset  := offsets(ptr)
  io.train.ready       := learning && io.test.ready
  io.prefetchOffset    := offset
  io.prefetchDisable   := disable
  io.phaseEnd          := RegNext(finished, false.B)
  io.phaseOffset       := RegEnable(nextBestOffset, 2.S(params.offsetBits.W), finished)
  io.phaseScore        := RegEnable(nextBestScore, 0.U(params.scoreBits.W), finished)
  assert(!io.result.valid || resultPtr < params.offsetList.size.U, "BOP result uses an invalid candidate pointer")
}
