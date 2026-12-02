/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.prefetch

import anserl2.{CacheParams, PrefetchReq}
import chisel3._
import chisel3.util._

/** Prefetch address emitted by an upstream L1D prefetcher. The address is already physical; translation is outside this
  * interface.
  */
class L1PrefetchReq extends Bundle {
  val addr     = UInt(64.W)
  val source   = UInt(2.W)
  val traceTag = Bool()
}

class PrefetchReceiver(p: CacheParams, depth: Int = 4) extends Module {
  require(depth > 0, "L1 prefetch capture depth must be positive")
  val io = IO(new Bundle {
    val enable       = Input(Bool())
    val in           = Flipped(Valid(new L1PrefetchReq))
    val out          = Decoupled(new PrefetchReq(p))
    val dropped      = Output(Valid(new L1PrefetchReq))
    val droppedCount = Output(UInt(32.W))
  })

  val queue     = Module(new Queue(new PrefetchReq(p), depth, pipe = false, flow = false))
  val dropCount = RegInit(0.U(32.W))
  val accepted  = io.enable && io.in.valid && queue.io.enq.ready
  val dropped   = io.in.valid && (!io.enable || !queue.io.enq.ready)

  queue.io.enq.valid         := accepted
  queue.io.enq.bits          := 0.U.asTypeOf(new PrefetchReq(p))
  queue.io.enq.bits.address  := Cat(io.in.bits.addr(p.addrBits - 1, p.lineOffsetBits), 0.U(p.lineOffsetBits.W))
  queue.io.enq.bits.unique   := false.B
  queue.io.enq.bits.source   := io.in.bits.source
  queue.io.enq.bits.traceTag := io.in.bits.traceTag
  io.out                     <> queue.io.deq

  io.dropped.valid := dropped
  io.dropped.bits  := io.in.bits
  io.droppedCount  := dropCount
  when(dropped)(dropCount := dropCount + 1.U)
}
