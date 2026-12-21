// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.array

import chisel3._
import chisel3.util._
import utils.SinglePortSRAMTemplate

import ansercore.Parameters
import ansercore.cache.dcache.{DCacheBundle, DCacheModule}

class TagReadReq(implicit p: Parameters) extends DCacheBundle {
  val idx   = UInt(SetBits.W)
  val wayEn = UInt(NumWays.W)
}

class TagWriteReq(implicit p: Parameters) extends TagReadReq {
  // The tag SRAM no longer stores this WPU field. Keep it in the write request for port compatibility.
  val vaddr = UInt(VTagBits.W)
  val tag   = UInt(TagBits.W)
}

// One bank contains 256 sets with two tags per address.
class TagSRAMBank(implicit p: Parameters) extends DCacheModule {
  val io = IO(new Bundle {
    val read      = Input(Valid(UInt(SetBits.W)))
    val resp      = Output(Vec(WaysPerTagBank, UInt(TagBits.W)))
    val respValid = Output(Bool())
    val write     = Flipped(DecoupledIO(new Bundle {
      val idx     = UInt(SetBits.W)
      val wayMask = UInt(WaysPerTagBank.W)
      val tag     = UInt(TagBits.W)
    }))
  })

  io.write.ready := true.B
  val read = io.read.valid && !io.write.valid
  val addr = Mux(io.write.valid, io.write.bits.idx, io.read.bits)
  io.respValid := RegNext(read, false.B)

  // Separate SRAMs let the way mask select writes without a read-modify-write cycle.
  val tagSrams = Seq.fill(WaysPerTagBank)(Module(new SinglePortSRAMTemplate(UInt(TagBits.W), NumSets)))
  for ((sram, w) <- tagSrams.zipWithIndex) {
    val write = io.write.fire && io.write.bits.wayMask(w)
    sram.io.en    := read || write
    sram.io.wen   := write
    sram.io.addr  := addr
    sram.io.wdata := io.write.bits.tag
    io.resp(w)    := sram.io.rdata
  }
}

// Two banks form a four-way tag replica.
class TagArray(implicit p: Parameters) extends DCacheModule {
  val nTagBanks = NumWays / WaysPerTagBank
  require(NumWays == nTagBanks * WaysPerTagBank)

  val io = IO(new Bundle {
    val read      = Flipped(DecoupledIO(new TagReadReq))
    val resp      = Output(Vec(NumWays, UInt(TagBits.W)))
    val respValid = Output(Bool())
    val write     = Flipped(DecoupledIO(new TagWriteReq))
  })

  val banks = Seq.fill(nTagBanks)(Module(new TagSRAMBank))

  io.write.ready := true.B
  // A write to either bank blocks the full-set read this cycle.
  io.read.ready  := !io.write.valid

  for (b <- 0 until nTagBanks) {
    val baseWay = b * WaysPerTagBank
    val wayMask = io.write.bits.wayEn(baseWay + WaysPerTagBank - 1, baseWay)
    banks(b).io.write.valid        := io.write.valid && wayMask.orR
    banks(b).io.write.bits.idx     := io.write.bits.idx
    banks(b).io.write.bits.wayMask := wayMask
    banks(b).io.write.bits.tag     := io.write.bits.tag

    banks(b).io.read.valid := io.read.fire
    banks(b).io.read.bits  := io.read.bits.idx
    for (w <- 0 until WaysPerTagBank) {
      io.resp(baseWay + w) := banks(b).io.resp(w)
    }
  }
  io.respValid := RegNext(io.read.fire, false.B)

  assert(!io.write.valid || PopCount(io.write.bits.wayEn) === 1.U, "tag write must select exactly one way")
}

class DuplicatedTagArray(implicit p: Parameters) extends DCacheModule {

  val io = IO(new Bundle {
    val read      = Vec(NumPipePorts, Flipped(DecoupledIO(new TagReadReq)))
    val resp      = Output(Vec(NumPipePorts, Vec(NumWays, UInt(TagBits.W))))
    val respValid = Output(Vec(NumPipePorts, Bool()))
    val write     = Flipped(DecoupledIO(new TagWriteReq))
  })

  val arrays = Seq.fill(NumPipePorts)(Module(new TagArray))
  io.write.ready := true.B

  for (i <- 0 until NumPipePorts) {
    arrays(i).io.write.valid := io.write.valid
    arrays(i).io.write.bits  := io.write.bits
    arrays(i).io.read        <> io.read(i)
    io.resp(i)               := arrays(i).io.resp
    io.respValid(i)          := arrays(i).io.respValid
  }
}
