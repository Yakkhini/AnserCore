// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.rename.RenameRedirect

/** Replaces the existing WB register; does not introduce another pipeline stage. */
class RobWbPreprocess(val params: BundleParams, val config: RobParams) extends Module {
  private val topology           = config.wbTopology
  val io                         = IO(new Bundle {
    val in       = Input(topology.rawPorts(params))
    val redirect = Input(Valid(new RenameRedirect(params)))
    val out      = Output(topology.preparedPorts(params))
  })
  val accepted                   = io.in.map { w =>
    val killed = io.redirect.valid && RobPtr
      .fromUInt(w.bits.robIdx, config)
      .needFlush(RobPtr.fromUInt(io.redirect.bits.robIdx, config), io.redirect.bits.flushItself)
    w.valid && !killed
  }
  // Each unordered pair is expressed once; unsupported pairs exist only in assertions.
  val pairs                      = (for {
    i <- topology.sources.indices
    j <- 0 until i
  } yield {
    val same = accepted(i) && accepted(j) && io.in(i).bits.robIdx === io.in(j).bits.robIdx
    if (!topology.compatible(i, j)) assert(!same, "incompatible sources completed the same ROB identity")
    (i, j) -> same
  }).toMap
  def same(i: Int, j: Int): Bool = if (i == j) accepted(i) else pairs((i.max(j), i.min(j)))
  val counts                     = topology.sources.indices.map(i => PopCount(topology.peers(i).map(j => same(i, j))))
  for {
    i <- topology.sources.indices
    j <- 0 until i if topology.compatible(i, j)
  } {
    when(same(i, j))(assert(counts(i) === counts(j), "same ROB identity has inconsistent completion counts"))
  }
  val delayed                    = RegInit(0.U.asTypeOf(topology.preparedPorts(params)))
  for (i <- topology.sources.indices) {
    delayed(i).valid := accepted(i)
    when(accepted(i)) {
      assert(counts(i) <= params.uop.maxWbPerEntry.U, "completion count exceeds ROB task capacity")
      delayed(i).bits.fromFull(io.in(i).bits)
      delayed(i).bits.completedCountField.foreach(_ := counts(i))
    }
  }
  io.out := delayed
}
