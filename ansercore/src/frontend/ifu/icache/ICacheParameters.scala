// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.icache

import chisel3._
import chisel3.util._

import ansercore.frontend.ifu.HasIFUParameters

case class ICacheParameters(
  // icache
  sizeKB:        Int    = 32,
  nWays:         Int    = 4,
  replacement:   String = "plru",
  // mshr
  mshrSize:      Int    = 8,
  // SRAM banking
  dataBankBytes: Int    = 16, // bytes per bank in one cacheline
  tagNumBanks:   Int    = 1,  // interleave sets across tag banks
) {
  require(nWays > 1)
  require(tagNumBanks > 0 && isPow2(tagNumBanks), "tagNumBanks must be a positive power of two")
  require(
    Seq("random", "lru", "plru").contains(replacement),
    "replacement must be random, lru, or plru",
  )
}

trait HasICacheParameters extends HasIFUParameters {
  def icacheParameters = ifuParameters.icache

  def TagNumBanks = icacheParameters.tagNumBanks

  def numWays           = icacheParameters.nWays
  def numSets           = icacheParameters.sizeKB * 1024 / CachelineBytes / numWays
  def replacement       = icacheParameters.replacement
  def perSetReplacement = replacement != "random"

  def SetIdxWidth = log2Ceil(numSets) // cacheline
  def OffsetWidth = log2Ceil(CachelineBytes)

  def TagBankIdxWidth = log2Ceil(TagNumBanks)

  def VaddrAliasWidth = math.max(0, OffsetWidth + SetIdxWidth - PageOffsetWidth)

  def PageSetIdxWidth = SetIdxWidth - VaddrAliasWidth

  def HasVaddrAlias = VaddrAliasWidth > 0
  require(SetIdxWidth > VaddrAliasWidth)
  require(isPow2(numSets), "numSets must be a power of two")
  require(numSets % TagNumBanks == 0, "numSets must be divisible by TagNumBanks")

  def TagWidth = if (HasVaddrAlias) { paddrWidth - PageOffsetWidth }
  else { paddrWidth - SetIdxWidth - OffsetWidth }

  def DataBankBytes = icacheParameters.dataBankBytes
  require(DataBankBytes > 0 && CachelineBytes % DataBankBytes == 0, "data banks must evenly divide a cacheline")
  require(DataBankBytes                       % MinInstBytes == 0, "a data bank must contain whole instruction slots")
  def DataNumBanks  = CachelineBytes / DataBankBytes
  def DataWidth     = DataBankBytes * 8

  // A fetch starting at the last halfword of the first bank stops at the end of the cache line.
  def FetchBankCountMax = {
    val startByte = DataBankBytes - MinInstBytes
    val lastByte  = (startByte + FrontendBlockBytes).min(CachelineBytes) - 1
    lastByte / DataBankBytes + 1
  }

  // mshr
  def NumMshrs     = icacheParameters.mshrSize
  def MshrIdxWidth = log2Ceil(NumMshrs)

}
