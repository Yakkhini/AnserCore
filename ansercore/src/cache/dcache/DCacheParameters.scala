// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache

import chisel3.util.{log2Ceil, log2Up}
import ansercore.{CoreConstant, HasAnserParameters}
import anserl2.compactchi.{CompactCHIParams, CompactCHIUpstreamNodeId}

/*
 * DCache configuration
 *
 * Centralize cache capacity, array geometry,
 * request concurrency and queue depths.
 */

case class DCacheParameters(
  nSets:           Int = 256,
  nWays:           Int = 4,
  nMissEntries:    Int = 16,
  nProbeEntries:   Int = 16,
  nReleaseEntries: Int = 18,
  nBanks:          Int = 8,

  // The upstream interface requires two load pipelines.
  loadPipelineWidth: Int = 2,

  // Clean victims use Evict, not WriteEvictFull.
  alwaysReleaseData: Boolean = false,

  // Use Compact-CHI single-core upstream node IDs. DCache is node 2.
  // Compact-CHI has no downstream node ID constant, so L2 defaults to 0.
  dcacheNodeId: Int = CompactCHIUpstreamNodeId.DCache, // DCache = 2
  l2NodeId:     Int = 0,

  // SoC / Core interface
  nLQEntries: Int = 16,
  reqIdWidth: Int = 6,
) {
  require(nBanks > 0 && (1 << log2Ceil(nBanks)) == nBanks)
  require(nSets > 0 && (1 << log2Ceil(nSets)) == nSets)
  require(CoreConstant.CachelineBytes % nBanks == 0, "a cache line must split into whole-byte banks")
  require(nLQEntries > 0)

  // the first version of DCache
  require(nSets == 256 && nWays == 4 && nBanks == 8)
  require(nMissEntries == 16 && nProbeEntries == 16 && nReleaseEntries == 18)
  require(nReleaseEntries > nMissEntries)
  require(loadPipelineWidth == 2)
  require(!alwaysReleaseData)
  require(dcacheNodeId == CompactCHIUpstreamNodeId.DCache && l2NodeId >= 0)
}

trait HasDCacheParameters extends HasAnserParameters {
  protected lazy val dcacheParams = p.dcacheParameters

  def PAddrBits         = paddrWidth
  def VAddrBits         = vaddrWidth
  def XLEN              = CoreConstant.XLEN
  def QuadWordBits      = 2 * XLEN
  def QuadWordBytes     = QuadWordBits / 8
  def ReqIdWidth        = dcacheParams.reqIdWidth
  def LoadPipelineWidth = dcacheParams.loadPipelineWidth

  // [physical tag | page index | bank | byte within bank]; virtual index may overlap the tag.
  def NumSets            = dcacheParams.nSets
  def NumWays            = dcacheParams.nWays
  def NumBanks           = dcacheParams.nBanks
  def BlockBytes         = CachelineBytes
  def BlockBits          = CachelineBits
  def BankWordBits       = BlockBits / NumBanks
  def BankWordBytes      = BankWordBits / 8
  def BankOffsetBits     = log2Ceil(BankWordBytes)
  def BankBits           = log2Ceil(NumBanks)
  def BlockOffsetBits    = log2Ceil(BlockBytes)
  def SetBits            = log2Ceil(NumSets)
  def WayBits            = log2Ceil(NumWays)
  def UntagBits          = BlockOffsetBits + SetBits
  // VIPT: aliased set bits remain part of the physical tag.
  def VTagBits           = VAddrBits - UntagBits
  def PageOffsetBits     = PageOffsetWidth
  def PhysicalTagOffset  = UntagBits.min(PageOffsetBits)
  def TagBits            = PAddrBits - PhysicalTagOffset
  def TagAliasBits       = UntagBits - PhysicalTagOffset
  def DirectMapWayOffset = UntagBits + SetBits

  // Tag/Meta, way reservation and PLRU ports place loads first and MainPipe last.
  // Writeback queries add a CMO port. Miss arbitration gives MainPipe priority on port 0.
  def MainPipePort        = LoadPipelineWidth
  def NumPipePorts        = MainPipePort + 1
  def CMOQueryPort        = NumPipePorts
  def NumWriteBackQueries = CMOQueryPort + 1
  def MainPipeMissPort    = 0
  def LoadMissPortBase    = MainPipeMissPort + 1
  def NumMissPorts        = LoadMissPortBase + LoadPipelineWidth

  def WaysPerTagBank    = 2
  def LoadResponseBanks = QuadWordBits / BankWordBits
  def SnoopOffsetBits   = PAddrBits - chi.snoopAddrBits
  def BeatsPerLine      = DCacheToL2BeatsPerLine
  def BeatCountBits     = log2Ceil(BeatsPerLine + 1)

  def NumMissEntries    = dcacheParams.nMissEntries
  def NumProbeEntries   = dcacheParams.nProbeEntries
  def NumReleaseEntries = dcacheParams.nReleaseEntries
  def MissIdBits        = log2Up(NumMissEntries)
  def ProbeIdBits       = log2Up(NumProbeEntries)
  def ReleaseIdBits     = log2Up(NumReleaseEntries)
  def AlwaysReleaseData = dcacheParams.alwaysReleaseData
  def chiWayBits        = WayBits

  lazy val chi = CompactCHIParams(
    addrBits     = PAddrBits,
    tagAliasBits = TagAliasBits,
    dataBits     = DCacheToL2DataWidth,
    dataIdBits   = DCacheToL2BeatWidth,
  )

  // TXREQ: MSHR [0, NumMissEntries), then CMO. TXEVT: writebacks follow CMO.
  def cmoTxnIdInt: Int            = NumMissEntries
  def wbTxnIdBaseInt: Int         = cmoTxnIdInt + 1
  def wbTxnIdInt(entry: Int): Int = {
    require(entry >= 0 && entry < NumReleaseEntries)
    wbTxnIdBaseInt + entry
  }

  def NumSourceTypes         = 10
  def SourceTypeWidth        = log2Up(NumSourceTypes)
  def LOAD_SOURCE            = 0
  def STORE_SOURCE           = 1
  def AMO_SOURCE             = 2
  def DCACHE_PREFETCH_SOURCE = 3
  def SOFT_PREFETCH          = 4

}
