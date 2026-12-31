// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore

import chisel3.util.log2Ceil
import ansercore.frontend.FrontendParameters
import ansercore.mmu.{MMUConstant, MMUParameters}
import ansercore.cache.dcache.DCacheParameters

case class Parameters(
  paddrBits:          Int                = Kconfig.paBits,
  decodeWidth:        Int                = 4,
  numPredQueryPorts:  Int                = 1,
  frontendParameters: FrontendParameters = FrontendParameters(),
  mmuParameters:      MMUParameters      = MMUParameters(),
  dcacheParameters:   DCacheParameters   = DCacheParameters(),
  enWPU:              Boolean            = false, // wpu not implemented yet.
)

trait HasAnserParameters {
  implicit val p: Parameters = Parameters()
  def coreParams             = p
  def paddrWidth             = p.paddrBits
  def PageOffsetWidth        = MMUConstant.PageOffsetWidth
  def vpnWidth               = p.mmuParameters.svMode.Levels * MMUConstant.LevelVPNWidth
  def vaddrWidth             = vpnWidth + PageOffsetWidth
  def ppnWidth               = paddrWidth - PageOffsetWidth

  def InstOffsetWidth       = CoreConstant.InstOffsetWidth
  def PCWidth               = vaddrWidth - InstOffsetWidth
  def FrontendBlockBytes    = p.frontendParameters.frontendBlockBytes
  def MinInstBytes          = CoreConstant.MinInstBytes
  def FetchBlockNumSlots    = FrontendBlockBytes / MinInstBytes
  def FetchBlockOffsetWidth = log2Ceil(FetchBlockNumSlots)
  def DecodeWidth           = p.decodeWidth
  def NumPredQueryPorts     = p.numPredQueryPorts

  def CachelineBytes            = CoreConstant.CachelineBytes
  def CachelineBits             = CoreConstant.CachelineBits
  def ICacheToL2DataWidth       = 256
  def ICacheToL2DataBytes       = ICacheToL2DataWidth / 8
  def ICacheToL2AddrOffsetWidth = log2Ceil(ICacheToL2DataBytes)
  def ICacheToL2BeatAddrWidth   = paddrWidth - ICacheToL2AddrOffsetWidth
  def ICacheToL2BeatsPerLine    = CachelineBits / ICacheToL2DataWidth
  def ICacheToL2BeatWidth       = log2Ceil(ICacheToL2BeatsPerLine)

  def DCacheToL2DataWidth       = 256
  def DCacheToL2DataBytes       = DCacheToL2DataWidth / 8
  def DCacheToL2AddrOffsetWidth = log2Ceil(DCacheToL2DataBytes)
  def DCacheToL2BeatAddrWidth   = paddrWidth - DCacheToL2AddrOffsetWidth
  def DCacheToL2BeatsPerLine    = CachelineBits / DCacheToL2DataWidth
  def DCacheToL2BeatWidth       = log2Ceil(DCacheToL2BeatsPerLine)
}
