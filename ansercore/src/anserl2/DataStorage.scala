/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.utils.GatedSplittedSRAM
import chisel3._
import chisel3.util._

/** Single-ported line store with the documented two-step read latency: request at s3, SRAM read register at s4, line
  * data at s5. The backing array has four parallel data partitions with gated clocks and one physical read/write port
  * per partition. DataStorage does not implement ECC; io.error is retained as a compatibility output and is fixed low.
  * The MCP2 timing contract is unchanged. Observed data/error are a debug-only view enabled by
  * CacheParams.debugObservation and are zero otherwise.
  */
class DataStorage(p: CacheParams) extends Module {
  val io = IO(new Bundle {
    val en            = Input(Bool())
    val req           = Input(Valid(new DSRequest(p)))
    val wdata         = Input(new DSBlock(p))
    val rdata         = Output(new DSBlock(p))
    val error         = Output(Bool())
    val observeSet    = Input(UInt(p.setBits.W))
    val observeWay    = Input(UInt(p.wayBits.W))
    val observed      = Output(new DSBlock(p))
    val observedError = Output(Bool())
  })

  val array      = Module(
    new GatedSplittedSRAM(
      p.sets * p.ways,
      p.lineBits,
      dataSplit  = 4,
      clockGated = p.storageClockGated,
      debug      = p.debugObservation,
    )
  )
  val arrayIndex = Cat(io.req.bits.way, io.req.bits.set)
  array.io.read.valid         := io.en && io.req.valid && !io.req.bits.wen
  array.io.read.bits          := arrayIndex
  array.io.write.valid        := io.en && io.req.valid && io.req.bits.wen
  array.io.write.bits.addr    := arrayIndex
  array.io.write.bits.mask    := 1.U
  array.io.write.bits.data(0) := io.wdata.asUInt
  array.io.observeAddr        := Cat(io.observeWay, io.observeSet)
  io.observed                 := array.io.observed(0).asTypeOf(new DSBlock(p))
  io.observedError            := false.B

  // s4 register: the SRAM presents the word one cycle after the request; capturing it here lands the data at s5.
  val read_q = RegNext(array.io.data(0), 0.U)
  io.rdata := read_q.asTypeOf(new DSBlock(p))
  io.error := false.B

  val previousWrite = RegNext(io.en && io.req.valid && io.req.bits.wen, false.B)
  val previousWdata = RegEnable(io.wdata.asUInt, io.en && io.req.valid && io.req.bits.wen)
  assert(!previousWrite || io.wdata.asUInt === previousWdata, "DataStorage write data was not held")
  assert(!(io.en && RegNext(io.en, false.B)), "DataStorage MCP2 requests overlap")
  assert(
    !(RegNext(io.en && io.req.valid, false.B) &&
      io.req.bits.asUInt =/= RegNext(io.req.bits.asUInt, 0.U)),
    "DataStorage request was not held",
  )
}
