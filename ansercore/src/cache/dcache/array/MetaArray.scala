// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.array

import chisel3._
import chisel3.util._

import ansercore.Parameters
import ansercore.cache.dcache.{DCacheBundle, DCacheModule, MetaState}

class MetaReadReq(implicit p: Parameters) extends DCacheBundle {
  val idx   = UInt(SetBits.W)
  val wayEn = UInt(NumWays.W)
}

class MetaWriteReq(implicit p: Parameters) extends MetaReadReq {
  val meta = new MetaData
}

object MetaData {
  def INVALID      = MetaState.I
  def SHARED_CLEAN = MetaState.SC
  def UNIQUE_CLEAN = MetaState.UC
  def UNIQUE_DIRTY = MetaState.UD
}
class MetaData(implicit p: Parameters) extends DCacheBundle {
  val coh = UInt(2.W) // I0 SC1 UC2 UD3

  def isValid: Bool = coh =/= MetaData.INVALID
  def isDirty: Bool = coh === MetaData.UNIQUE_DIRTY
}

// Ports 0 and 1 serve the load pipelines. Port 2 serves MainPipe.
// Reads are always ready. A simultaneous write to the same set forwards the new value into the read register.
class MetaArray(implicit p: Parameters) extends DCacheModule {

  val io = IO(new Bundle {
    val read      = Vec(NumPipePorts, Flipped(DecoupledIO(new MetaReadReq)))
    val resp      = Output(Vec(NumPipePorts, Vec(NumWays, new MetaData)))
    val respValid = Output(Vec(NumPipePorts, Bool()))
    val write     = Flipped(DecoupledIO(new MetaWriteReq))
  })

  val meta = RegInit(0.U.asTypeOf(Vec(NumSets, Vec(NumWays, new MetaData))))

  io.write.ready := true.B
  when(io.write.fire) {
    for (w <- 0 until NumWays) {
      when(io.write.bits.wayEn(w)) {
        meta(io.write.bits.idx)(w) := io.write.bits.meta
      }
    }
  }
  assert(!io.write.valid || PopCount(io.write.bits.wayEn) <= 1.U, "meta write must select at most one way")

  for (i <- 0 until NumPipePorts) {
    val req = io.read(i)
    req.ready := true.B
    // Forward same-cycle writes to the same set. The new metadata is still visible one cycle later.
    val readData = Wire(Vec(NumWays, new MetaData))
    readData        := meta(req.bits.idx)
    when(io.write.fire && io.write.bits.idx === req.bits.idx) {
      for (w <- 0 until NumWays) {
        when(io.write.bits.wayEn(w)) {
          readData(w) := io.write.bits.meta
        }
      }
    }
    io.resp(i)      := RegEnable(readData, req.fire)
    io.respValid(i) := RegNext(req.fire, false.B)
  }
}
