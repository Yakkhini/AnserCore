/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.prefetch

import chisel3._
import chisel3.util._

/** Training delay queue. Full entries drop a newly accepted training sample, including a simultaneous full dequeue,
  * rather than backpressuring the demand path. The offered expired head stays immutable until consumed.
  */
class DelayQueue(addrBits: Int, params: BOPParameters = BOPParameters()) extends Module {
  require(addrBits > 6)
  private val indexBits = log2Ceil(params.dQEntries)
  private val delayBits = log2Ceil(params.dQMaxLatency)
  val io                = IO(new Bundle {
    val delayCycles = Input(UInt(delayBits.W)) // zero selects the configured default
    val in          = Flipped(Decoupled(UInt((addrBits - 6).W)))
    val out         = Decoupled(UInt(addrBits.W))
    val dropped     = Output(Bool())
    val busy        = Output(Bool())
  })
  val addresses         = Reg(Vec(params.dQEntries, UInt((addrBits - 6).W)))
  val delays            = RegInit(VecInit(Seq.fill(params.dQEntries)(0.U(delayBits.W))))
  val head              = RegInit(0.U(indexBits.W))
  val tail              = RegInit(0.U(indexBits.W))
  val count             = RegInit(0.U(log2Ceil(params.dQEntries + 1).W))
  io.busy := count =/= 0.U
  val full    = count === params.dQEntries.U
  val latency = Mux(io.delayCycles === 0.U, params.dQLatency.U, io.delayCycles)
  io.in.ready  := true.B
  io.out.valid := count =/= 0.U && delays(head) === 0.U
  io.out.bits  := Cat(addresses(head), 0.U(6.W))
  io.dropped   := io.in.fire && full
  val insert             = io.in.fire && !full
  for (i <- 0 until params.dQEntries) {
    when(delays(i) =/= 0.U)(delays(i) := delays(i) - 1.U)
  }
  when(insert) {
    assert(latency < params.dQMaxLatency.U, "delay queue latency exceeds counter range")
    addresses(tail) := io.in.bits
    delays(tail)    := latency
    tail            := tail + 1.U
  }
  when(io.out.fire)(head             := head + 1.U)
  when(insert =/= io.out.fire)(count := Mux(insert, count + 1.U, count - 1.U))
}
