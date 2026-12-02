/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import chisel3._
import chisel3.util.Cat

/** Canonical namespace/local-ID layout used before any top-level truncation. */
object CompactCHIIdLayout {
  def prefix(id: UInt, totalBits: Int, lowBits: Int): UInt =
    if (totalBits == lowBits) 0.U else id(totalBits - 1, lowBits)

  def namespace(id: UInt, totalBits: Int): Bool = id(totalBits - 1)

  def slice(id: UInt, localBits: Int, sliceBits: Int): UInt =
    id(localBits + sliceBits - 1, localBits)

  def cacheableValid(id: UInt, totalBits: Int, localBits: Int, sliceBits: Int): Bool =
    !namespace(id, totalBits) && prefix(id, totalBits, localBits + sliceBits) === 0.U

  def mmioValid(id: UInt, totalBits: Int): Bool =
    namespace(id, totalBits) && id === (BigInt(1) << (totalBits - 1)).U(totalBits.W)

  def mmioValid(id: UInt, totalBits: Int, localBits: Int): Bool =
    id(totalBits - 1) && id(totalBits - 2, localBits) === 0.U

  def mmioEncoded(local: UInt, totalBits: Int, localBits: Int): UInt =
    Cat(1.U(1.W), 0.U((totalBits - 1 - localBits).W), local)
}

/** Small reusable guard module; top-level route assertions use the same helper. */
class CompactCHIIdGuard(
  upstreamDbidBits:    Int = 8,
  upstreamLocalBits:   Int = 5,
  downstreamTxnBits:   Int = 12,
  downstreamLocalBits: Int = 4,
  sliceBits:           Int = 2,
) extends Module {
  require(upstreamDbidBits > upstreamLocalBits + sliceBits)
  require(downstreamTxnBits > downstreamLocalBits + sliceBits + 1)
  val io = IO(new Bundle {
    val upRspDbid        = Input(UInt(upstreamDbidBits.W))
    val upDatDbid        = Input(UInt(upstreamDbidBits.W))
    val downRspTxn       = Input(UInt(downstreamTxnBits.W))
    val downDatTxn       = Input(UInt(downstreamTxnBits.W))
    val downRspPcrdGrant = Input(Bool())
    val upRspValid       = Output(Bool())
    val upDatValid       = Output(Bool())
    val downRspValid     = Output(Bool())
    val downDatValid     = Output(Bool())
  })
  io.upRspValid := CompactCHIIdLayout.cacheableValid(io.upRspDbid, upstreamDbidBits, upstreamLocalBits, sliceBits)
  io.upDatValid   := CompactCHIIdLayout.cacheableValid(io.upDatDbid, upstreamDbidBits, upstreamLocalBits, sliceBits) ||
    CompactCHIIdLayout.mmioValid(io.upDatDbid, upstreamDbidBits)
  io.downRspValid := io.downRspPcrdGrant ||
    CompactCHIIdLayout.cacheableValid(io.downRspTxn, downstreamTxnBits, downstreamLocalBits, sliceBits) ||
    CompactCHIIdLayout.mmioValid(io.downRspTxn, downstreamTxnBits)
  io.downDatValid := CompactCHIIdLayout.cacheableValid(
    io.downDatTxn,
    downstreamTxnBits,
    downstreamLocalBits,
    sliceBits,
  ) ||
    CompactCHIIdLayout.mmioValid(io.downDatTxn, downstreamTxnBits)
}
