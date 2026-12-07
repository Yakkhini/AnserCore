/* Configurable PRF with address banks and data splits. Low address bits select the bank; high bits select its
 * entry. Each bank has numDataSplits arrays. Reads are asynchronous and registered by AnsDataPath to preserve
 * data0-to-data1 timing; writes are synchronous. Defaults are four address banks and four 16-bit splits,
 * configurable through AnsPrfConfig.
 */
package ansercore.backend.datapath

import chisel3._
import chisel3.util._

/** Banked PRF dimensions. numAddrBanks and numDataSplits must be 1, 2, 4 or 8, and numDataSplits must divide dataWidth.
  * numEntries need not divide evenly across banks; unused entries in the final bank are allowed.
  */
final case class AnsRegFileParams(
  numEntries:    Int,
  dataWidth:     Int,
  addrWidth:     Int,
  numRead:       Int,
  numWrite:      Int,
  numAddrBanks:  Int     = 4,
  numDataSplits: Int     = 4,
  hasZero:       Boolean = false,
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

/** Default PRF banking configuration, optionally passed to AnsDataPath. */
final case class AnsPrfConfig(
  intAddrBanks:  Int = 4,
  intDataSplits: Int = 4,
  fpAddrBanks:   Int = 4,
  fpDataSplits:  Int = 4,
)

class AnsRegFileReadPort(val p: AnsRegFileParams) extends Bundle {
  val addr = Input(UInt(p.addrWidth.W))
  val data = Output(UInt(p.dataWidth.W))
}

class AnsRegFileWritePort(val p: AnsRegFileParams) extends Bundle {
  val wen  = Input(Bool())
  val addr = Input(UInt(p.addrWidth.W))
  val data = Input(UInt(p.dataWidth.W))
}

class AnsRegFileIO(val p: AnsRegFileParams) extends Bundle {
  val read  = Vec(p.numRead, new AnsRegFileReadPort(p))
  val write = Vec(p.numWrite, new AnsRegFileWritePort(p))
}

class AnsRegFile(val p: AnsRegFileParams) extends Module {
  val io = IO(new AnsRegFileIO(p))

  private val numBanks       = p.numAddrBanks
  private val numSplits      = p.numDataSplits
  private val bankBits       = p.bankBits
  private val entriesPerBank = p.entriesPerBank
  private val sliceWidth     = p.sliceWidth
  private val entryBits      = math.max(1, log2Ceil(entriesPerBank))

  // mem(bank)(split)(entry)
  private val mem: Seq[Seq[Vec[UInt]]] = Seq.tabulate(numBanks) { _ =>
    Seq.tabulate(numSplits) { _ =>
      Reg(Vec(entriesPerBank, UInt(sliceWidth.W)))
    }
  }

  private def bankOf(addr: UInt): UInt =
    if (numBanks == 1) 0.U else addr(bankBits - 1, 0)

  private def validAddr(addr: UInt): Bool = addr < p.numEntries.U

  private def entryOf(addr: UInt): UInt = {
    val raw       = addr >> bankBits
    val truncated = if (raw.getWidth > entryBits) raw(entryBits - 1, 0) else raw
    Mux(validAddr(addr), truncated, 0.U)
  }

  private def zeroAddr(addr: UInt): Bool =
    if (p.hasZero) addr === 0.U else false.B

  // Synchronous writes select only bankOf(addr) each cycle.
  for (w <- 0 until p.numWrite) {
    val addr  = io.write(w).addr
    val bank  = bankOf(addr)
    val entry = entryOf(addr)
    val wen   = io.write(w).wen && !zeroAddr(addr)
    for (b <- 0 until numBanks) {
      when(wen && bank === b.U) {
        for (s <- 0 until numSplits) {
          mem(b)(s)(entry) := io.write(w).data((s + 1) * sliceWidth - 1, s * sliceWidth)
        }
      }
    }
    assert(!io.write(w).wen || validAddr(addr), "AnsRegFile write address out of range")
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
    assert(!sameAddr, "AnsRegFile write ports write the same address")
  }

  // Asynchronous reads, registered externally by AnsDataPath.
  for (r <- 0 until p.numRead) {
    val addr   = io.read(r).addr
    val bank   = bankOf(addr)
    val entry  = entryOf(addr)
    val slices = (0 until numSplits).map { s =>
      if (numBanks == 1) {
        mem(0)(s)(entry)
      } else {
        Mux1H(
          (0 until numBanks).map(b => bank === b.U),
          (0 until numBanks).map(b => mem(b)(s)(entry)),
        )
      }
    }
    val raw    = if (numSplits == 1) slices.head else Cat(slices.reverse)
    io.read(r).data := Mux(validAddr(addr) && !zeroAddr(addr), raw, 0.U(p.dataWidth.W))
  }
}
