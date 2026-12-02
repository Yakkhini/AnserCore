/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.utils

import chisel3._
import chisel3.util._

class SRAMWrite(depth: Int, width: Int, ways: Int) extends Bundle {
  val addr = UInt(math.max(1, log2Ceil(depth)).W)
  val data = Vec(ways, UInt(width.W))
  val mask = UInt(ways.W)
}

class SRAMPort(depth: Int, width: Int, ways: Int) extends Bundle {
  val read        = Input(Valid(UInt(math.max(1, log2Ceil(depth)).W)))
  val write       = Input(Valid(new SRAMWrite(depth, width, ways)))
  val data        = Output(Vec(ways, UInt(width.W)))
  val observeAddr = Input(UInt(math.max(1, log2Ceil(depth)).W))
  val observed    = Output(Vec(ways, UInt(width.W)))
}

/** One physical read/write port with a per-way write mask. */
class SRAMTemplate(depth: Int, width: Int, ways: Int = 1, clockGated: Boolean = false, debug: Boolean = false)
    extends Module {
  require(depth > 0 && width > 0 && ways > 0)
  val io          = IO(new SRAMPort(depth, width, ways))
  val access      = io.read.valid || io.write.valid
  val memoryClock = if (clockGated) {
    val gate = Module(new ClockGate)
    gate.io.in      := clock
    gate.io.en      := access
    gate.io.test_en := false.B
    gate.io.out
  } else clock
  val memory      = SyncReadMem(depth, Vec(ways, UInt(width.W)))
  val address     = Mux(io.write.valid, io.write.bits.addr, io.read.bits)
  val raw         =
    memory.readWrite(address, io.write.bits.data, io.write.bits.mask.asBools, access, io.write.valid, memoryClock)
  val readValid   = RegNext(io.read.valid, false.B)
  io.data := Mux(readValid, raw, 0.U.asTypeOf(raw))
  assert(!(io.read.valid && io.write.valid), "single-port SRAM read/write overlap")

  if (debug) {
    val shadow = RegInit(VecInit(Seq.fill(depth)(0.U.asTypeOf(Vec(ways, UInt(width.W))))))
    when(io.write.valid) {
      for (way <- 0 until ways) {
        when(io.write.bits.mask(way))(shadow(io.write.bits.addr)(way) := io.write.bits.data(way))
      }
    }
    io.observed := shadow(io.observeAddr)
  } else io.observed := 0.U.asTypeOf(io.observed)
}

/** Set banking, way partitioning and data partitioning around SRAMTemplate. */
class SplittedSRAM(
  depth:      Int,
  width:      Int,
  ways:       Int     = 1,
  setSplit:   Int     = 1,
  waySplit:   Int     = 1,
  dataSplit:  Int     = 1,
  clockGated: Boolean = false,
  debug:      Boolean = false,
) extends Module {
  require(setSplit > 0 && isPow2(setSplit) && depth % setSplit == 0)
  require(waySplit > 0 && ways                      % waySplit == 0)
  require(dataSplit > 0 && width                    % dataSplit == 0)
  val io                 = IO(new SRAMPort(depth, width, ways))
  private val innerDepth = depth / setSplit
  private val bankBits   = log2Ceil(setSplit)
  private val innerWays  = ways / waySplit
  private val innerWidth = width / dataSplit
  def bankIndex(address:   UInt): UInt = if (setSplit == 1) 0.U else address(bankBits - 1, 0)
  def bankAddress(address: UInt): UInt = if (innerDepth == 1) 0.U else address >> bankBits
  val readBank                         = if (setSplit == 1) 0.U else RegEnable(bankIndex(io.read.bits), io.read.valid)
  val banks                            = Seq.tabulate(setSplit, waySplit, dataSplit) { (set, group, part) =>
    val bank = Module(new SRAMTemplate(innerDepth, innerWidth, innerWays, clockGated, debug))
    bank.io.read.valid      := io.read.valid && bankIndex(io.read.bits) === set.U
    bank.io.read.bits       := bankAddress(io.read.bits)
    bank.io.write.valid     := io.write.valid && bankIndex(io.write.bits.addr) === set.U
    bank.io.write.bits.addr := bankAddress(io.write.bits.addr)
    bank.io.write.bits.mask := io.write.bits.mask((group + 1) * innerWays - 1, group * innerWays)
    for (way <- 0 until innerWays) {
      bank.io.write.bits
        .data(way) := io.write.bits.data(group * innerWays + way)((part + 1) * innerWidth - 1, part * innerWidth)
    }
    bank.io.observeAddr     := bankAddress(io.observeAddr)
    bank
  }
  val readValid                        = RegNext(io.read.valid, false.B)
  for (way <- 0 until ways) {
    val group = way / innerWays
    val lane  = way % innerWays
    val parts = (0 until dataSplit).map { part =>
      val raw      = Mux1H((0 until setSplit).map(set => (readBank === set.U) -> banks(set)(group)(part).io.data(lane)))
      val observed = Mux1H(
        (0 until setSplit).map(set =>
          (bankIndex(io.observeAddr) === set.U) -> banks(set)(group)(part).io.observed(lane)
        )
      )
      (raw, observed)
    }
    io.data(way) := Mux(readValid, Cat(parts.reverse.map(_._1)), 0.U)
    io.observed(way) := Cat(parts.reverse.map(_._2))
  }
}

/** DataStorage's four gated data partitions. */
class GatedSplittedSRAM(depth: Int, width: Int, dataSplit: Int = 4, clockGated: Boolean = true, debug: Boolean = false)
    extends SplittedSRAM(depth, width, dataSplit = dataSplit, clockGated = clockGated, debug = debug)
