// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Configurable PRF with address banks and data splits. Low address bits select the bank; high bits select its
 * entry. Each bank has numDataSplits arrays. DataPath or each bank captures read data to preserve
 * data0-to-data1 timing; writes are synchronous. Defaults are four address banks and four 16-bit splits,
 * configurable through PrfConfig.
 */
package ansercore.backend.datapath

import chisel3._
import chisel3.util._

/** Banked PRF dimensions. numAddrBanks and numDataSplits must be 1, 2, 4 or 8, and numDataSplits must divide dataWidth.
  * numEntries need not divide evenly across banks; unused entries in the final bank are allowed.
  */
final case class RegFileParams(
  numEntries:     Int,
  dataWidth:      Int,
  addrWidth:      Int,
  numRead:        Int,
  numWrite:       Int,
  numAddrBanks:   Int     = 4,
  numDataSplits:  Int     = 4,
  hasZero:        Boolean = false,
  captureBanks:   Boolean = false,
  predecodeRead:  Boolean = false,
  predecodeWrite: Boolean = false,
) {
  require(numEntries > 0, "numEntries must be positive")
  require(dataWidth > 0, "dataWidth must be positive")
  require(addrWidth > 0, "addrWidth must be positive")
  require(numRead >= 0, "numRead must be non-negative")
  require(numWrite > 0, "numWrite must be positive")
  require(Seq(1, 2, 4, 8).contains(numAddrBanks), "numAddrBanks must be 1/2/4/8")
  require(Seq(1, 2, 4, 8).contains(numDataSplits), "numDataSplits must be 1/2/4/8")
  require(dataWidth % numDataSplits == 0, "dataWidth must be divisible by numDataSplits")
  require(numEntries <= (1 << addrWidth), "numEntries exceeds addrWidth")

  def bankBits: Int = log2Ceil(numAddrBanks)

  def entriesPerBank: Int = (numEntries + numAddrBanks - 1) / numAddrBanks

  def sliceWidth: Int = dataWidth / numDataSplits
}

/** Default PRF banking configuration, optionally passed to DataPath. */
final case class PrfConfig(
  intAddrBanks:  Int = 4,
  intDataSplits: Int = 4,
  fpAddrBanks:   Int = 4,
  fpDataSplits:  Int = 4,
)

/** Independent row and bank selects let arbitration finish after address decode. */
class RegFileSelection(rows: Int, banks: Int) extends Bundle {
  val row  = UInt(rows.W)
  val bank = UInt(banks.W)
}
object RegFileSelection {
  val intBanks                                 = PrfConfig().intAddrBanks
  private val intRows                          = (ansercore.backend.rename.RenameParams.intPhyRegs + intBanks - 1) / intBanks
  def integer                                  = new RegFileSelection(intRows, intBanks)
  def intAddress(addr: UInt): RegFileSelection = apply(addr, intRows, intBanks)

  def apply(addr: UInt, rows: Int, banks: Int): RegFileSelection = {
    val sel  = Wire(new RegFileSelection(rows, banks))
    val bits = log2Ceil(banks)
    sel.row  := UIntToOH(addr >> bits, rows)
    sel.bank := (if (banks == 1) 1.U else UIntToOH(addr(bits - 1, 0), banks))
    sel
  }
}

class RegFileReadPort(val p: RegFileParams) extends Bundle {
  val selection = Option.when(p.predecodeRead)(Input(new RegFileSelection(p.entriesPerBank, p.numAddrBanks)))
  val addr      = Input(UInt(p.addrWidth.W))
  val data      = Output(UInt(p.dataWidth.W))
}

class RegFileWritePort(val p: RegFileParams) extends Bundle {
  val selection = Option.when(p.predecodeWrite)(Input(new RegFileSelection(p.entriesPerBank, p.numAddrBanks)))
  val wen       = Input(Bool())
  val addr      = Input(UInt(p.addrWidth.W))
  val data      = Input(UInt(p.dataWidth.W))
}

class RegFileIO(val p: RegFileParams) extends Bundle {
  val read  = Vec(p.numRead, new RegFileReadPort(p))
  val write = Vec(p.numWrite, new RegFileWritePort(p))
}

class RegFile(val p: RegFileParams) extends Module {
  val io = IO(new RegFileIO(p))

  private val numBanks                 = p.numAddrBanks
  private val numSplits                = p.numDataSplits
  private val entriesPerBank           = p.entriesPerBank
  private val sliceWidth               = p.sliceWidth
  // mem(bank)(split)(entry)
  private val mem: Seq[Seq[Vec[UInt]]] = Seq.tabulate(numBanks) { _ =>
    Seq.tabulate(numSplits) { _ =>
      Reg(Vec(entriesPerBank, UInt(sliceWidth.W)))
    }
  }

  private def validAddr(addr: UInt): Bool = addr < p.numEntries.U

  private def zeroAddr(addr: UInt): Bool =
    if (p.hasZero) addr === 0.U else false.B

  private def decode(addr: UInt): RegFileSelection = RegFileSelection(addr, entriesPerBank, numBanks)
  val writes                                       = io.write.map { w =>
    val sel = w.selection.getOrElse(decode(w.addr))
    when(w.wen) {
      assert(validAddr(w.addr), "RegFile write address out of range")
      assert(sel.asUInt === decode(w.addr).asUInt, "write select and winning address disagree")
    }
    sel
  }
  // The arbiter guarantees unique nonzero destinations. Predecode per port
  // once and share the same local write hits across all data slices.
  for {
    b <- 0 until numBanks
    r <- 0 until entriesPerBank if r * numBanks + b < p.numEntries
  } {
    val hit  = io.write.zip(writes).map { case (w, sel) =>
      w.wen && sel.bank(b) && sel.row(r) && (!(p.hasZero && b == 0 && r == 0)).B
    }
    val data = Mux1H(hit, io.write.map(_.data))
    when(hit.reduce(_ || _)) {
      for (s <- 0 until numSplits) {
        mem(b)(s)(r) := data((s + 1) * sliceWidth - 1, s * sliceWidth)
      }
    }
  }

  // Rename/WbDataPath must prevent two ports from writing one address in the same cycle; assert defensively.
  // Writes to address zero are no-ops when hasZero is enabled and do not trigger this assertion.
  for {
    i <- 0 until p.numWrite
    j <- i + 1 until p.numWrite
  } {
    val sameAddr = io.write(i).wen && io.write(j).wen &&
      io.write(i).addr === io.write(j).addr &&
      !zeroAddr(io.write(i).addr)
    assert(!sameAddr, "RegFile write ports write the same address")
  }

  // Data0 captures the addressed row of each bank before the write edge.
  // The bank select and zero/range checks travel with the captured rows.
  for (r <- 0 until p.numRead) {
    val addr     = io.read(r).addr
    val valid    = validAddr(addr) && !zeroAddr(addr)
    val sel      = io.read(r).selection.getOrElse(decode(addr))
    val selected = Mux(valid, sel.bank, 0.U)
    val row      = sel.row
    val values   = VecInit(mem.map { bank =>
      Cat(bank.reverse.map(slice => Mux1H(row, slice)))
    })
    if (p.captureBanks) {
      io.read(r).data := Mux1H(RegNext(selected), RegNext(values))
    } else {
      io.read(r).data := Mux1H(selected, values)
    }
  }
}
