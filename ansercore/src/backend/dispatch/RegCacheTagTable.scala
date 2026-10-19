// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.dispatch

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._
import ansercore.backend.datapath.{RegCacheFill, RegCacheTags}

/** Dispatch hints mirror actual WB fills. DataPath revalidates every hint before use. */
class RegCacheTagTable(
  val params:        BundleParams = BundleParams(),
  val numReadPorts:  Int,
  val numWritePorts: Int,
  val nAlloc:        Int,
) extends Module {
  val io        = IO(new Bundle {
    val read       = Vec(
      numReadPorts,
      new Bundle {
        val ren   = Input(Bool())
        val tag   = Input(UInt(params.physicalRegWidth.W))
        val valid = Output(Bool())
        val addr  = Output(UInt(params.regCacheIndexWidth.W))
      },
    )
    val allocPregs = Input(Vec(nAlloc, Valid(UInt(params.physicalRegWidth.W))))
    val fill       = Input(Vec(numWritePorts, Valid(new RegCacheFill(params))))
    val flush      = Input(Bool())
  })
  val directory = Module(new RegCacheTags(params, numWritePorts, nAlloc))
  directory.io.alloc := io.allocPregs
  directory.io.fill  := io.fill
  directory.io.flush := io.flush
  for (r <- io.read) {
    val allocated = io.allocPregs.map(a => a.valid && a.bits === r.tag).reduce(_ || _)
    val hits      = VecInit(directory.io.valid.indices.map { i =>
      val overwritten = io.fill.map(f => f.valid && f.bits.slot === i.U).reduce(_ || _)
      directory.io.valid(i) && directory.io.tags(i) === r.tag && !overwritten
    })
    r.valid := r.ren && hits.asUInt.orR && !allocated && !io.flush
    r.addr := OHToUInt(hits)
    when(r.valid)(assert(PopCount(hits) === 1.U, "ambiguous RegCache hint"))
  }
}
