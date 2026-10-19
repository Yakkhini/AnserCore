// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.datapath

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

/** A committed-to-PRF cache fill; both tag copies consume this event on the same edge. */
class RegCacheFill(val params: BundleParams) extends Bundle {
  val slot = UInt(params.regCacheIndexWidth.W)
  val tag  = UInt(params.physicalRegWidth.W)
}

/** Shared update rules for the Dispatch hint directory and the authoritative data-side tags. */
class RegCacheTags(val params: BundleParams, numWrite: Int, nAlloc: Int) extends Module {
  val io    = IO(new Bundle {
    val fill  = Input(Vec(numWrite, Valid(new RegCacheFill(params))))
    val alloc = Input(Vec(nAlloc, Valid(UInt(params.physicalRegWidth.W))))
    val flush = Input(Bool())
    val valid = Output(Vec(params.regCacheEntries, Bool()))
    val tags  = Output(Vec(params.regCacheEntries, UInt(params.physicalRegWidth.W)))
  })
  val valid = RegInit(VecInit(Seq.fill(params.regCacheEntries)(false.B)))
  val tags  = Reg(Vec(params.regCacheEntries, UInt(params.physicalRegWidth.W)))
  io.valid := valid
  io.tags  := tags
  def allocated(tag: UInt): Bool = io.alloc.map(a => a.valid && a.bits === tag).reduce(_ || _)
  for (i <- 0 until params.regCacheEntries) {
    val hits        = io.fill.map(f => f.valid && f.bits.slot === i.U)
    val tag         = Mux1H(hits, io.fill.map(_.bits.tag))
    val replacedTag = io.fill.map(f => f.valid && f.bits.tag === tags(i)).reduce(_ || _)
    when(io.flush) {
      valid(i) := false.B
    }.elsewhen(VecInit(hits).asUInt.orR) {
      valid(i) := !allocated(tag) && tag =/= 0.U
      tags(i)  := tag
    }.elsewhen(allocated(tags(i)) || replacedTag) {
      valid(i) := false.B
    }
    assert(PopCount(VecInit(hits)) <= 1.U, "multiple cache fills select the same slot")
    for (j <- 0 until i) {
      assert(!(valid(i) && valid(j) && tags(i) === tags(j)), "duplicate valid RegCache tag")
    }
  }
  for (f <- io.fill) when(f.valid) {
    assert(f.bits.slot < params.regCacheEntries.U, "RegCache fill slot out of range")
  }
}

/** Integer cache filled only by actual PRF writes. Reads validate hints before consuming data. */
class RegCache(
  val params:   BundleParams = BundleParams(),
  val numRead:  Int,
  val numWrite: Int,
) extends Module {
  require(params.regCacheEntries >= numWrite, "cache must fit a full cycle of fills")
  val io        = IO(new Bundle {
    val read  = Vec(
      numRead,
      new Bundle {
        val ren  = Input(Bool())
        val addr = Input(UInt(params.regCacheIndexWidth.W))
        val tag  = Input(UInt(params.physicalRegWidth.W))
        val hit  = Output(Bool())
        val data = Output(UInt(params.xlen.W))
      },
    )
    val write = Input(Vec(numWrite, new RegisterWriteBundle(params.physicalRegWidth, params.xlen)))
    val alloc = Input(Vec(params.renameWidth, Valid(UInt(params.physicalRegWidth.W))))
    val flush = Input(Bool())
    val fill  = Output(Vec(numWrite, Valid(new RegCacheFill(params))))
  })
  val directory = Module(new RegCacheTags(params, numWrite, params.renameWidth))
  directory.io.fill  := io.fill
  directory.io.alloc := io.alloc
  directory.io.flush := io.flush
  val data                       = Reg(Vec(params.regCacheEntries, UInt(params.xlen.W)))
  val nextSlot                   = RegInit(0.U(params.regCacheIndexWidth.W))
  def allocated(tag: UInt): Bool = io.alloc.map(a => a.valid && a.bits === tag).reduce(_ || _)
  val fills                      = io.write.map(w => w.wen && w.addr =/= 0.U && !allocated(w.addr) && !io.flush)
  def wrap(offset: UInt): UInt   = {
    val sum = nextSlot +& offset
    Mux(sum >= params.regCacheEntries.U, sum - params.regCacheEntries.U, sum)
  }
  for (w <- 0 until numWrite) {
    io.fill(w).valid     := fills(w)
    io.fill(w).bits.slot := wrap(if (w == 0) 0.U else PopCount(fills.take(w)))
    io.fill(w).bits.tag  := io.write(w).addr
    when(fills(w))(data(io.fill(w).bits.slot) := io.write(w).data)
  }
  when(VecInit(fills).asUInt.orR)(nextSlot := wrap(PopCount(fills)))
  when(io.flush)(nextSlot := 0.U)
  for (r <- io.read) {
    val overwritten = io.fill.map(f => f.valid && (f.bits.slot === r.addr || f.bits.tag === r.tag)).reduce(_ || _)
    r.hit  := r.ren && r.addr < params.regCacheEntries.U && directory.io.valid(r.addr) &&
      directory.io.tags(r.addr) === r.tag && !allocated(r.tag) && !overwritten && !io.flush
    r.data := RegEnable(data(r.addr), r.hit)
    when(r.hit)(assert(directory.io.tags(r.addr) === r.tag, "RegCache operand tag mismatch"))
  }
}
