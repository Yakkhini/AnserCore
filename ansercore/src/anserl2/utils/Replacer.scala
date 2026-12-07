/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.utils

import chisel3._
import chisel3.util._

/** Compact CHI access classification bits used by the replacement policy. */
object ReplacementRequest {
  def apply(reused: Bool, eviction: Bool, prefetch: Bool, refill: Bool): UInt =
    Cat(reused, eviction, prefetch, refill)
}

/** Track whether the selected line has already been reused. */
object OriginTracking {
  def next(origin: Vec[Bool], way: UInt, hit: Bool): Vec[Bool] = {
    val result = WireDefault(origin)
    result(way) := hit
    result
  }
}

private object RRIP {

  /** Two-bit RRIP update with saturating age for ways excluded from selection. */
  def next(state: Vec[UInt], way: UInt, hit: Bool, invalid: Bool, coldInsertion: UInt, request: UInt): Vec[UInt] = {
    val result         = Wire(Vec(state.length, UInt(2.W)))
    val age            = 3.U(2.W) - state(way)
    val demand         = (request(2, 0) === 0.U && hit) ||
      request(2, 0) === 1.U || request === 12.U
    val prefetchRefill = request(2, 0) === 3.U
    val coldEviction   = request === 4.U || request(2, 0) === 6.U
    for (i <- state.indices) {
      val aged = state(i) +& age
      result(i) := Mux(
        way === i.U,
        Mux(demand, 0.U, Mux(prefetchRefill, 1.U, Mux(coldEviction, coldInsertion, state(i)))),
        Mux(hit || invalid, state(i), Mux(aged(2), 3.U, aged(1, 0))),
      )
    }
    result
  }
}

object StaticRRIP {
  def next(state: Vec[UInt], way: UInt, hit: Bool, invalid: Bool, request: UInt): Vec[UInt] =
    RRIP.next(state, way, hit, invalid, 2.U(2.W), request)
}

object BRRIP {
  def next(state: Vec[UInt], way: UInt, hit: Bool, invalid: Bool, request: UInt): Vec[UInt] =
    RRIP.next(state, way, hit, invalid, 3.U(2.W), request)
}

object DRRIP {
  def next(state: Vec[UInt], way: UInt, hit: Bool, invalid: Bool, bimodal: Bool, request: UInt): Vec[UInt] =
    Mux(bimodal, BRRIP.next(state, way, hit, invalid, request), StaticRRIP.next(state, way, hit, invalid, request))

  /** Complementary set selection for the two insertion policies. */
  def leaders(set: UInt, setBits: Int): (Bool, Bool) = {
    if (setBits < 2) (true.B, false.B)
    else {
      val boundary = setBits - (setBits >> 1) - 1
      val upper    = set(setBits - 1, boundary)
      val lower    = set(boundary, 0)
      (upper === lower, upper === ~lower)
    }
  }

  /** Update the selector for a successful leader-set refill miss. */
  def nextPsel(psel: UInt, srripLeader: Bool, brripLeader: Bool, refillMiss: Bool): UInt =
    Mux(
      refillMiss && srripLeader && psel =/= 1023.U,
      psel + 1.U,
      Mux(refillMiss && brripLeader && psel =/= 0.U, psel - 1.U, psel),
    )
}

/** Set-dueling control; policy selection uses PSEL before this cycle's update. */
class DRRIP(setBits: Int) extends Module {
  val io                         = IO(new Bundle {
    val set        = Input(UInt(setBits.max(1).W))
    val refillMiss = Input(Bool())
    val bimodal    = Output(Bool())
    val psel       = Output(UInt(10.W))
  })
  val psel                       = RegInit(512.U(10.W))
  val (srripLeader, brripLeader) = DRRIP.leaders(io.set, setBits)
  io.bimodal := !srripLeader && (brripLeader || psel(9))
  io.psel    := psel
  psel       := DRRIP.nextPsel(psel, srripLeader, brripLeader, io.refillMiss)
}

object ReplacementWay {

  /** Maximal-RRPV, lowest-way selection with invalid-way preference and busy-way exclusion. */
  def select(state: Vec[UInt], wayMask: UInt, occupied: UInt, invalid: UInt): (Bool, UInt) = {
    val allowed        = wayMask & ~occupied
    val invalidAllowed = invalid & allowed
    val eligible       = VecInit(state.indices.map(i => Mux(allowed(i), state(i), 0.U)))
    val maximum        = eligible.reduce((a, b) => Mux(a >= b, a, b))
    val candidates     = VecInit(state.indices.map(i => allowed(i) && state(i) === maximum)).asUInt
    val way            =
      Mux(invalidAllowed.orR, PriorityEncoder(invalidAllowed), Mux(allowed.orR, PriorityEncoder(candidates), 0.U))
    (allowed.orR, way)
  }
}
