// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.missqueue

import chisel3._
import chisel3.util._

import ansercore.Parameters
import ansercore.cache.dcache.DCacheModule

// Priority: MainPipe > LoadPipe 0 > LoadPipe 1. Unselected pipelines see ready low and retry.
class MissArb(implicit p: Parameters) extends DCacheModule {
  val io = IO(new Bundle {
    val in  = Flipped(Vec(NumMissPorts, DecoupledIO(new MissReq)))
    val out = DecoupledIO(new MissReq)
  })

  val sel = PriorityEncoder(io.in.map(_.valid))
  io.out.valid := io.in.map(_.valid).reduce(_ || _)
  io.out.bits  := PriorityMux(io.in.map(_.valid), io.in.map(_.bits))
  for (i <- io.in.indices) {
    io.in(i).ready := io.out.ready && io.out.valid && sel === i.U
  }
}
