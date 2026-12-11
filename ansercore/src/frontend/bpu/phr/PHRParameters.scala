// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.phr

import chisel3._
import chisel3.util._
import ansercore.frontend.bpu.HasBPUParameters
import ansercore.frontend.bpu.NamedTuple

class FoldedHistoryInfo(
  val HistoryLength: Int,
  val FoldedLength:  Int,
) extends NamedTuple[(Int, Int)] {
  require(HistoryLength > 0, "HistoryLength must be > 0")
  require(FoldedLength > 0, "FoldedLength must be > 0")

  def asTuple: (Int, Int) =
    (HistoryLength, FoldedLength)
}

case class PHRParameters(
  shamt:                 Int = 2,
  pathHashWidth:         Int = 14,
  pipelineReserveChunks: Int = 2,
) {
  require(pathHashWidth % shamt == 0)
}

trait HasPHRParameters extends HasBPUParameters {
  def phrParameters = bpuParameters.phrParameters

  def Shamt                 = phrParameters.shamt
  def HashWidth             = phrParameters.pathHashWidth
  def PipelineReserveChunks = phrParameters.pipelineReserveChunks

  def HashChunks   = HashWidth / Shamt
  def RemainChunks = HashChunks - 1

  def MaxHistoryBits       = MaxTableHistoryLength
  def LogicalHistoryChunks = (MaxHistoryBits + Shamt - 1) / Shamt

  // Each taken path advances one slot. Reserve one per FTQ entry plus PipelineReserveChunks for the BPU pipeline.
  def UnalignedRingBits = MaxHistoryBits + (FTQSize + PipelineReserveChunks) * Shamt
  def RingBits          = (UnalignedRingBits + Shamt - 1) / Shamt * Shamt
  def RingChunks        = RingBits / Shamt
  def PtrWidth          = log2Up(RingChunks)

  // per FoldedHistoryInfo
  def FoldHistoryLength(implicit info: FoldedHistoryInfo): Int = info.HistoryLength
  def FoldedLength(implicit info:      FoldedHistoryInfo): Int = info.FoldedLength
  require(Shamt > 0, "Shamt must be > 0")
  require(HashWidth > 0, "HashWidth must be > 0")
  require(HashWidth % Shamt == 0, "HashWidth must divide by Shamt")
  require(PipelineReserveChunks >= 0, "PipelineReserveChunks must be >= 0")
  require(MaxHistoryBits > 0, "MaxHistoryBits must be > 0")
  require(RemainChunks * Shamt < MaxHistoryBits, "saved PHR bits must fit below the oldest history bit")
  require(RingChunks > LogicalHistoryChunks, "PHR storage must be longer than one logical history")
}
