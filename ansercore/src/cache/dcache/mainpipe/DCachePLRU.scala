// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.mainpipe

import chisel3._
import chisel3.util.{Cat, Valid}

import ansercore.Parameters
import ansercore.cache.dcache.{DCacheModule, ReplacementAccessBundle}

// Four-way tree PLRU: bit 0 set means the left pair was used recently, so pick a victim from the right pair.
class DCachePLRU(implicit p: Parameters) extends DCacheModule {
  require(NumWays == 4)

  val io = IO(new Bundle {
    // Ports 0 and 1 serve loads; port 2 handles installs or write hits. Later ports win for the same set.
    val access   = Vec(NumPipePorts, Flipped(Valid(new ReplacementAccessBundle)))
    val querySet = Input(UInt(SetBits.W))
    val victim   = Output(UInt(WayBits.W))
  })

  private val TreeBits = NumWays - 1
  val state            = RegInit(VecInit(Seq.fill(NumSets)(0.U(TreeBits.W))))

  def touch(old: UInt, way: UInt): UInt = {
    val left      = !way(1)
    val lowRecent = !way(0)
    val bit0      = Mux(left, 1.U(1.W), 0.U(1.W))
    val bit1      = Mux(left, lowRecent, old(1))
    val bit2      = Mux(left, old(2), lowRecent)
    Cat(bit2, bit1, bit0)
  }

  val here = state(io.querySet)
  io.victim := Mux(!here(0), Mux(here(1), 1.U, 0.U), Mux(here(2), 3.U, 2.U))

  val cur = Wire(Vec(NumPipePorts + 1, Vec(NumSets, UInt(TreeBits.W))))
  cur(0) := state
  for (i <- io.access.indices) {
    cur(i + 1) := cur(i)
    when(io.access(i).valid) {
      cur(i + 1)(io.access(i).bits.set) := touch(cur(i)(io.access(i).bits.set), io.access(i).bits.way)
    }
  }
  when(io.access.map(_.valid).reduce(_ || _)) {
    state := cur(NumPipePorts)
  }
}
