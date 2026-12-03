/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.prefetch

import anserl2.CacheParams
import chisel3._
import chisel3.util._

/** Each predictor can keep learning when its peer stops accepting samples. */
class BOPTrainingFanout(p: CacheParams) extends Module {
  val io = IO(new Bundle {
    val in      = Flipped(Decoupled(new PrefetchTrain(p)))
    val out     = Vec(2, Decoupled(new PrefetchTrain(p)))
    val dropped = Output(UInt(2.W))
    val queued  = Output(UInt(4.W))
  })

  io.in.ready := true.B
  val queues = Seq.fill(2)(Module(new Queue(new PrefetchTrain(p), 4)))
  for ((queue, out) <- queues.zip(io.out)) {
    queue.io.enq.valid := io.in.fire
    queue.io.enq.bits  := io.in.bits
    out                <> queue.io.deq
  }
  io.dropped := VecInit(queues.map(queue => io.in.fire && !queue.io.enq.ready)).asUInt
  io.queued := queues.map(_.io.count).reduce(_ +& _)
}
