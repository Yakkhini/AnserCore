/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import chisel3._
import chisel3.util.{log2Ceil, Cat}

final case class CacheParams(
  capacityBytes:       Int            = 1024 * 1024,
  ways:                Int            = 8,
  lineBytes:           Int            = ansercore.CoreConstant.CachelineBytes,
  beatBytes:           Int            = 32,
  // MSHR-owned refill/Victim data and downstream TXREQ capacity per Slice.
  mshrCount:           Int            = 16,
  // Compact CHI WBF/Snoop receive reservations; kept separate from MSHR slots.
  wbbReserved:         Int            = 8,
  mmioBridgeSize:      Int            = 16,
  addrBits:            Int            = 48,
  // Compact CHI TagAlias_Width. Zero is legal and makes every alias match.
  aliasBits:           Int            = 1,
  // Elaborate the combinational Directory/DataStorage observation views used
  // by the unit tests. Production elaboration keeps them zero so the large
  // arrays stay pure SRAM structures without an asynchronous read path.
  debugObservation:    Boolean        = false,
  // Production elaboration enables ICGs; RTL simulators default to plain clocks.
  storageClockGated:   Boolean        = false,
  // CoupledL2 L2Param compatibility: storage ECC/DFT/MBIST are deliberately off.
  tagECC:              Option[String] = None,
  dataECC:             Option[String] = None,
  hasMbist:            Boolean        = false,
  hasSramCtl:          Boolean        = false,
  // Only explicitly configured Type 1 requesters may receive Unique on ReadShared.
  writableRequesters:  Set[Int]       = Set.empty,
  observeReplayStalls: Boolean        = false,
) {
  require(
    writableRequesters.forall(id => id >= 0 && id < (1 << ProtocolWidths.nodeId)),
    "writable requester ID must fit UpstreamNodeID",
  )
  require(tagECC.isEmpty && dataECC.isEmpty, "storage ECC is disabled in AnserL2")
  require(!hasMbist && !hasSramCtl, "DFT/MBIST are disabled in AnserL2")
  val sliceCount: Int     = 4
  require(capacityBytes > 0, "capacityBytes must be positive")
  require(ways > 0 && (ways & (ways - 1)) == 0, "ways must be a power of two")
  require(lineBytes > 0 && (lineBytes & (lineBytes - 1)) == 0, "lineBytes must be a power of two")
  require(beatBytes > 0 && lineBytes % beatBytes == 0, "beatBytes must divide lineBytes")
  require(mshrCount > 0 && wbbReserved >= 0, "buffer sizes must be positive")
  require(aliasBits >= 0, "aliasBits must be non-negative")
  require(
    mmioBridgeSize > 0 && (mmioBridgeSize & (mmioBridgeSize - 1)) == 0,
    "mmioBridgeSize must be a positive power of two",
  )
  private val bytesPerSet = sliceCount.toLong * ways * lineBytes
  require(capacityBytes.toLong       % bytesPerSet == 0, "capacityBytes must divide evenly across slices, ways, and lines")
  val sets: Int           = (capacityBytes.toLong / bytesPerSet).toInt
  require(sets > 0 && (sets & (sets - 1)) == 0, "derived sets must be a power of two")
  val setBits: Int        = log2Ceil(sets)
  val wayBits: Int        = math.max(1, log2Ceil(ways))
  val lineOffsetBits: Int = log2Ceil(lineBytes)
  val beatBits: Int       = log2Ceil(beatBytes)
  val beatCount: Int      = lineBytes / beatBytes
  val sliceBits: Int      = log2Ceil(sliceCount)
  val tagBits: Int        = addrBits - lineOffsetBits - sliceBits - setBits
  val mshrBits: Int       = math.max(1, log2Ceil(mshrCount))
  val mmioBits: Int       = math.max(1, log2Ceil(mmioBridgeSize))
  // A zero-width field cannot be compared; width 0 is matched in Scala and
  // stores one unused zero bit here.
  val aliasWidth: Int     = math.max(1, aliasBits)
  // IDs [0, mshrCount) are MSHR data slots; the upper reservation range is
  // shared by Compact CHI WBF and reverse-Snoop receive contexts.
  val wbbEntries: Int     = mshrCount + wbbReserved
  val wbbBits: Int        = math.max(1, log2Ceil(math.max(1, wbbEntries)))
  val dataBits: Int       = beatBytes * 8
  val lineBits: Int       = lineBytes * 8
  val setMask: BigInt     = BigInt(sets - 1)

  require(addrBits > lineOffsetBits + sliceBits + setBits, "address width is too small")

  def setOf(address: BigInt): Int    = ((address >> (lineOffsetBits + sliceBits)) & setMask).toInt
  def tagOf(address: BigInt): BigInt = address >> (lineOffsetBits + sliceBits + setBits)
}

object CacheAddress {
  def set(address: UInt, p: CacheParams): UInt                         =
    if (p.setBits == 0) 0.U else address(p.lineOffsetBits + p.sliceBits + p.setBits - 1, p.lineOffsetBits + p.sliceBits)
  def tag(address: UInt, p: CacheParams): UInt                         =
    address(p.addrBits - 1, p.lineOffsetBits + p.sliceBits + p.setBits)
  def restore(tag: UInt, set: UInt, sliceId: UInt, offset: UInt): UInt =
    Cat(tag, set, sliceId, offset)
}

object Widths {
  def index(entries: Int): Int = math.max(1, log2Ceil(math.max(1, entries)))
}
