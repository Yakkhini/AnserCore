// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.array

import chisel3._
import chisel3.util._
import utils.SinglePortSRAMTemplate

import ansercore.Parameters
import ansercore.cache.dcache.{DCacheBundle, DCacheModule, LQPtr}

class L1BankedDataReadReq(implicit p: Parameters) extends DCacheBundle {
  val wayEn = Bits(NumWays.W)
  val addr  = Bits(VAddrBits.W)
}

class L1BankedDataReadReqWithMask(implicit p: Parameters) extends DCacheBundle {
  // This one-hot mask selects a way in split arrays. Shared-address banks read all ways regardless of the mask.
  val wayEn    = Bits(NumWays.W)
  // VIPT requires the virtual set index in addr(13, 6). A physical index would lose the alias bits.
  val addr     = Bits(VAddrBits.W)
  val addrDup  = Bits(VAddrBits.W)
  val bankMask = Bits(NumBanks.W)
  val kill     = Bool()
  val lqIdx    = new LQPtr
}

// Four ways from one bank. Load response slots 0 and 1 hold the low and high banks of a 128-bit read.
class L1BankedDataReadResult(implicit p: Parameters) extends DCacheBundle {
  val data = Vec(NumWays, UInt(BankWordBits.W))
}

class DataLineReadReq(implicit p: Parameters) extends DCacheBundle {
  val addr     = UInt(PAddrBits.W)
  val wayEn    = UInt(NumWays.W)
  val bankMask = UInt(NumBanks.W)
}

class DataLineReadResp(implicit p: Parameters) extends DCacheBundle {
  val bankMask = UInt(NumBanks.W)
  val data     = Vec(NumBanks, Vec(NumWays, UInt(BankWordBits.W)))
}

class DataWriteReq(implicit p: Parameters) extends DCacheBundle {
  val addr     = UInt(PAddrBits.W)
  val wayEn    = UInt(NumWays.W)
  val bankMask = UInt(NumBanks.W)
  val data     = Vec(NumBanks, UInt(BankWordBits.W))
}

abstract class AbstractBankedDataArray(splitWays: Boolean)(implicit p: Parameters) extends DCacheModule {
  val nLoad = LoadPipelineWidth

  val io = IO(new Bundle {
    val load                  = Vec(nLoad, Flipped(DecoupledIO(new L1BankedDataReadReqWithMask)))
    // Assert if the read cannot proceed this cycle. Replay rather than waiting for ready.
    val bankConflict          = Output(Vec(nLoad, Bool()))
    val bankConflictSlow      = Output(Vec(nLoad, Bool()))
    val disableLoadFastWakeup = Output(Vec(nLoad, Bool()))
    // Indexed by load and bank slot. Valid one cycle after a conflict-free handshake.
    val loadResp              = Output(Vec(nLoad, Vec(LoadResponseBanks, new L1BankedDataReadResult)))
    val loadRespValid         = Output(Vec(nLoad, Bool()))

    val line     = Flipped(DecoupledIO(new DataLineReadReq))
    val lineResp = ValidIO(new DataLineReadResp)

    val write = Flipped(DecoupledIO(new DataWriteReq))
  })

  val loadGo    = Wire(Vec(nLoad, Bool()))
  val loadIdx   = Wire(Vec(nLoad, UInt(SetBits.W)))
  val loadMask  = Wire(Vec(nLoad, UInt(NumBanks.W)))
  val loadBank0 = Wire(Vec(nLoad, UInt(BankBits.W)))
  for (i <- 0 until nLoad) {
    loadGo(i)    := io.load(i).valid && !io.load(i).bits.kill
    loadIdx(i)   := getSetIndex(io.load(i).bits.addr)
    loadMask(i)  := io.load(i).bits.bankMask
    loadBank0(i) := getBankIndex(io.load(i).bits.addr)
  }

  val writeMask = Mux(io.write.valid, io.write.bits.bankMask, 0.U)
  val lineIdx   = getSetIndex(io.line.bits.addr)
  val lineMask  = Mux(io.line.valid, io.line.bits.bankMask, 0.U)

  def overlap(a:          UInt, b: UInt): Bool = (a & b) =/= 0.U
  private def shareWay(a: UInt, b: UInt): Bool = if (splitWays) overlap(a, b) else true.B
  private val loadWays                         = io.load.map(_.bits.wayEn)

  val writeBlock = Wire(Vec(nLoad, Bool()))
  val lineBlock  = Wire(Vec(nLoad, Bool()))
  val loadBlock  = Wire(Vec(nLoad, Bool()))
  for (i <- 0 until nLoad) {
    writeBlock(i) := loadGo(i) && overlap(loadMask(i), writeMask) && shareWay(loadWays(i), io.write.bits.wayEn)
    lineBlock(i)  := loadGo(i) && overlap(loadMask(i), lineMask) && loadIdx(i) =/= lineIdx &&
      shareWay(loadWays(i), io.line.bits.wayEn)
  }

  // Reads of the same SRAM set can share a port. Arbitrate different sets by age, breaking ties in favor of port 0.
  val both       = loadGo(0) && loadGo(1) && overlap(loadMask(0), loadMask(1)) &&
    shareWay(loadWays(0), loadWays(1)) && loadIdx(0) =/= loadIdx(1)
  val port1Older = io.load(1).bits.lqIdx.isOlderThan(io.load(0).bits.lqIdx)
  loadBlock(0) := both && port1Older
  loadBlock(1) := both && !port1Older

  val conflict = Wire(Vec(nLoad, Bool()))
  for (i <- 0 until nLoad) {
    val kill = io.load(i).bits.kill
    // Writes, line reads and competing loads can all cause conflicts. Replay the affected load.
    conflict(i)                 := loadGo(i) && (writeBlock(i) || lineBlock(i) || loadBlock(i))
    io.bankConflict(i)          := conflict(i)
    io.disableLoadFastWakeup(i) := conflict(i)
    io.load(i).ready            := kill || !conflict(i)
  }
  io.bankConflictSlow := RegNext(io.bankConflict)

  io.write.ready := true.B
  io.line.ready  := !(overlap(io.line.bits.bankMask, writeMask) && shareWay(io.line.bits.wayEn, io.write.bits.wayEn))

  val writeIdx = getSetIndex(io.write.bits.addr)

  // Each way has its own write enable. In shared-address mode all ways read the same set;
  // in split mode each way arbitrates only requests that select it.
  val readData = Wire(Vec(NumBanks, Vec(NumWays, UInt(BankWordBits.W))))
  for {
    b <- 0 until NumBanks
    w <- 0 until NumWays
  } {
    def selected(mask: UInt): Bool = if (splitWays) mask(w) else true.B

    val write   = writeMask(b) && io.write.bits.wayEn(w)
    val line    = io.line.fire && io.line.bits.bankMask(b) && selected(io.line.bits.wayEn)
    val loads   = io.load.zipWithIndex.map { case (port, i) =>
      port.fire && !port.bits.kill && loadMask(i)(b) && selected(loadWays(i))
    }
    val readIdx = Mux(line, lineIdx, Mux(loads(0), loadIdx(0), loadIdx(1)))

    val sram = Module(new SinglePortSRAMTemplate(UInt(BankWordBits.W), NumSets))
    sram.suggestName(s"dataBank_${b}_way_$w")
    sram.io.en     := write || line || loads.reduce(_ || _)
    sram.io.wen    := write
    sram.io.addr   := Mux(write, writeIdx, readIdx)
    sram.io.wdata  := io.write.bits.data(b)
    readData(b)(w) := sram.io.rdata
  }

  // Preserve way positions in the response. In split mode only the selected slot is valid.
  for (i <- 0 until nLoad) {
    val issue = io.load(i).fire && !io.load(i).bits.kill && !conflict(i)
    val bank0 = RegEnable(loadBank0(i), issue)
    val is128 = RegEnable(PopCount(loadMask(i)) > 1.U, issue)
    io.loadRespValid(i)    := RegNext(issue, false.B)
    io.loadResp(i)(0).data := readData(bank0)
    io.loadResp(i)(1).data := readData(bank0 + 1.U)
    when(!is128) {
      io.loadResp(i)(1).data.foreach(_ := 0.U)
    }
  }

  val lineIssue = io.line.fire
  io.lineResp.valid         := RegNext(lineIssue, false.B)
  io.lineResp.bits.bankMask := RegEnable(io.line.bits.bankMask, lineIssue)
  io.lineResp.bits.data     := readData

  assert(!io.write.valid || PopCount(io.write.bits.wayEn) <= 1.U, "data write must select at most one way")
  for (i <- 0 until nLoad) {
    val is128 = io.load(i).valid && PopCount(io.load(i).bits.bankMask) > 1.U
    assert(!is128 || loadBank0(i) =/= (NumBanks - 1).U, "128-bit data read must not cross a cache line")
  }
  if (splitWays) {
    for (i <- 0 until nLoad) {
      assert(!loadGo(i) || PopCount(loadWays(i)) === 1.U, "single-way load must select one way")
    }
    assert(!io.line.valid || PopCount(io.line.bits.wayEn) === 1.U, "single-way line read must select one way")
  }
}

class BankedDataArray(implicit p: Parameters) extends AbstractBankedDataArray(splitWays = false)

class SramedDataArray(implicit p: Parameters) extends AbstractBankedDataArray(splitWays = true)
