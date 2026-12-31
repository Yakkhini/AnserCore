// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend

import ansercore.backend.Bundles.{AddressParams, CompactPC}
import chisel3._
import chisel3.util._

object Address {
  def canPack(pc: UInt, config: AddressParams = AddressParams()): Bool   = {
    val upper = pc(config.xlen - 1, config.addressBits)
    !pc(0) && (!upper.orR || upper.andR)
  }
  def pack(pc: UInt, config: AddressParams = AddressParams()): CompactPC = {
    val result = Wire(new CompactPC(config))
    result.low       := pc(config.addressBits - 1, 1)
    result.upperOnes := pc(config.xlen - 1)
    result
  }
  def bareFault(pc: UInt, config: AddressParams = AddressParams()): Bool =
    pc(config.xlen - 1, config.addressBits).orR

  def pageFault(pc: UInt, virtualBits: Int): Bool = {
    require(virtualBits == 39 || virtualBits == 48)
    pc(63, virtualBits) =/= Fill(64 - virtualBits, pc(virtualBits - 1))
  }

  /** Fetch mode is zero for M-mode/Bare, eight for Sv39, or nine for Sv48. */
  def fetchFault(pc: UInt, mode: UInt): UInt = MuxLookup(mode, Mux(bareFault(pc), 1.U(6.W), 0.U(6.W)))(
    Seq(8.U -> Mux(pageFault(pc, 39), 12.U(6.W), 0.U(6.W)), 9.U -> Mux(pageFault(pc, 48), 12.U(6.W), 0.U(6.W)))
  )

  def frontendPC(halfword: UInt, mode: UInt): UInt = {
    require(halfword.getWidth == 47)
    Cat(Fill(16, mode =/= 0.U && halfword(46)), halfword, 0.U(1.W))
  }
}
