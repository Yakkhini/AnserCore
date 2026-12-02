/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.prefetch

import chisel3._
import chisel3.util._

/** Direct-mapped recent-request table with XOR-folded indexing. Lookup takes two cycles and wins the single port over
  * writes.
  */
class RecentRequestTable(addrBits: Int, params: BOPParameters = BOPParameters()) extends Module {
  require(addrBits >= 9)
  private val entries            = params.effectiveEntries(addrBits)
  private val idxBits            = log2Ceil(entries)
  private val tagBits            = params.effectiveTagBits(addrBits)
  require(addrBits - 6 >= 2 * idxBits && addrBits - 6 >= idxBits + tagBits)
  val io                         = IO(new Bundle {
    val write  = Flipped(Decoupled(UInt(addrBits.W)))
    val lookup = Flipped(Decoupled(new TestOffsetReq(addrBits, params)))
    val result = Valid(new TestOffsetResp(params))
  })
  val valid                      = RegInit(VecInit(Seq.fill(entries)(false.B)))
  val tags                       = RegInit(VecInit(Seq.fill(entries)(0.U(tagBits.W))))
  def index(address: UInt): UInt = {
    val line = address(addrBits - 1, 6)
    line(idxBits - 1, 0) ^ line(2 * idxBits - 1, idxBits)
  }
  def tag(address: UInt): UInt   = address(6 + idxBits + tagBits - 1, 6 + idxBits)
  val offsetBytes                = (io.lookup.bits.offset.pad(addrBits) << 6).asUInt
  val previous                   = (io.lookup.bits.address - offsetBytes)(addrBits - 1, 0)
  io.lookup.ready := true.B
  io.write.ready := !io.lookup.valid
  when(io.write.fire) {
    valid(index(io.write.bits)) := true.B
    tags(index(io.write.bits))  := tag(io.write.bits)
  }
  val s1Valid                    = RegNext(io.lookup.fire, false.B)
  val s1Ptr                      = RegEnable(io.lookup.bits.ptr, io.lookup.fire)
  val s1Hit                      = RegEnable(valid(index(previous)) && tags(index(previous)) === tag(previous), io.lookup.fire)
  io.result.valid := RegNext(s1Valid, false.B)
  io.result.bits.ptr := RegEnable(s1Ptr, s1Valid)
  io.result.bits.hit := RegEnable(s1Hit, s1Valid)
  assert(!(io.write.fire && io.lookup.fire), "RR table read and write share one port")
}
