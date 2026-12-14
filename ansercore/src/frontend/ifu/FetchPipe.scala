// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu

import chisel3._
import chisel3.util._
import ansercore.frontend.{FTQFetch, FrontendExcept, IFUToFTQIO}
import ansercore.frontend.ftq.FTQPtr
import ansercore.frontend.ifu.icache._
import ansercore.frontend.ifu.ibuffer.IBufferReq
import ansercore.frontend.ifu.predecode.PreDecode
import ansercore.frontend.ifu.wayLookupQueue.WayLookupPacket

class FetchPipe extends IFUModule with HasICacheParameters {
  class FetchPipeIO extends IFUBundle {
    val flush              = Input(Bool())
    val bpuOverride        = Flipped(Valid(new FTQPtr))
    val fetch              = Flipped(Decoupled(new FTQFetch))
    val wayLookup          = Flipped(Decoupled(new WayLookupPacket))
    val icache             = new ICacheFetchIO
    val predecodeQueryResp = Input(new IFUFetchPrediction)
    val toFTQ              = new IFUToFTQIO
    val toIBuffer          = Decoupled(new IBufferReq)
  }
  val io = IO(new FetchPipeIO)

  val predecode = Module(new PreDecode)

  val lineSlotBits                  = log2Ceil(CachelineBytes / MinInstBytes)
  def overridden(ptr: FTQPtr): Bool = io.bpuOverride.valid && ptr > io.bpuOverride.bits

  val s1Valid           = RegInit(false.B)
  val s2Valid           = RegInit(false.B)
  val s1Fetch           = Reg(new FTQFetch)
  val s2Fetch           = Reg(new FTQFetch)
  val s1Ready           = Wire(Bool())
  val s2Ready           = Wire(Bool())
  val predecodeRedirect = Wire(Bool())

  // ----------------------- WayLookup head -----------------------------//
  val lookupCacheInfo    = io.wayLookup.bits.wayLookupInfo.cacheInfo
  val lookupWay          = lookupCacheInfo.wayMask
  val lookupExcept       = io.wayLookup.bits.exceptInfo
  val lookupHasException = FrontendExcept.hasException(lookupExcept)
  val lookupITLB         = io.wayLookup.bits.wayLookupInfo.itlbInfo
  val lookupCacheable    = !lookupITLB.isNC && !lookupITLB.isMMIO
  io.icache.mshrProbe.setIdx := lookupCacheInfo.vSetIdx
  io.icache.mshrProbe.wayOH  := lookupWay
  val lookupHeadUsable = io.wayLookup.valid &&
    (lookupHasException || (lookupCacheable && !io.icache.mshrProbe.refillPending))

  // ----------------------- S0: issue the data read ---------------------//
  val s0Fetch       = io.fetch.bits
  // FTQ clears fetch.valid on redirects and overrides.
  val s0Valid       = io.fetch.valid
  // The frontend PC is already in halfwords. High bits select the SRAM row.
  val s0DataReadIdx = s0Fetch.startPC(lineSlotBits + SetIdxWidth - 1, 0)
  // An older parallel fetch reserves the queue head in S1 and consumes it in S2.
  val olderParallel = (s1Valid && s1Fetch.parallel) || (s2Valid && s2Fetch.parallel)
  val s0SerialCanGo = !olderParallel && lookupHeadUsable
  val s0LookupCanGo = s0Fetch.parallel || s0SerialCanGo
  val s0NeedsRead   = s0Fetch.parallel || !lookupHasException
  val s0CacheCanGo  = !s0NeedsRead || io.icache.req.ready
  val s0CanGo       = s0LookupCanGo && s0CacheCanGo
  val s0ValidOut    = s0Valid && s0CanGo
  io.icache.req.valid               := s0Valid && s0LookupCanGo && s1Ready && s0NeedsRead
  io.icache.req.bits.setIdx         := s0DataReadIdx(s0DataReadIdx.getWidth - 1, lineSlotBits)
  io.icache.req.bits.halfwordOffset := s0DataReadIdx(lineSlotBits - 1, 0)
  io.icache.req.bits.readWayMask    := Mux(s0Fetch.parallel, Fill(numWays, 1.U(1.W)), lookupWay)
  io.fetch.ready                    := s0CanGo && s1Ready
  val s0Fire      = io.fetch.fire
  val s0SerialPop = s0Fire && !s0Fetch.parallel

  // ----------------------- S1: advance the SRAM response ---------------//
  val s1Flush    = io.flush || predecodeRedirect || overridden(s1Fetch.ftqPtr)
  val s1ValidOut = s1Valid && !s1Flush
  val s1Fire     = s1ValidOut && s2Ready
  s1Ready          := !s1Valid || s1Flush || s2Ready
  when(s1Ready)(s1Valid := s0ValidOut)
  when(s0Fire)(s1Fetch  := s0Fetch)
  val s1SerialWay = RegEnable(lookupWay, s0SerialPop)
  val s1SerialExcept = RegEnable(lookupExcept, s0SerialPop)
  io.icache.s1Fire := s1Fire

  // ----------------------- S2: select the way and predecode ------------//
  val s2Flush        = io.flush || overridden(s2Fetch.ftqPtr)
  when(s2Ready)(s2Valid := s1Fire)
  when(s1Fire)(s2Fetch  := s1Fetch)
  val s2SerialWay    = RegEnable(s1SerialWay, s1Fire)
  val s2SerialExcept = RegEnable(s1SerialExcept, s1Fire)
  val s2Way          = Mux(s2Fetch.parallel, lookupWay, s2SerialWay)
  val s2Except       = Mux(s2Fetch.parallel, lookupExcept, s2SerialExcept)
  val s2HasException = FrontendExcept.hasException(s2Except)
  io.icache.s2FetchWayOH := s2Way
  val s2Inst         = io.icache.s2Inst
  val s2CanGo        = !s2Fetch.parallel || lookupHeadUsable
  io.toIBuffer.valid := s2Valid && !s2Flush && s2CanGo
  val s2Fire         = io.toIBuffer.fire
  s2Ready := !s2Valid || s2Flush || (s2CanGo && io.toIBuffer.ready)
  val s2ParallelPop  = s2Fire && s2Fetch.parallel
  io.wayLookup.ready := s2ParallelPop || s0SerialPop

  io.toFTQ.predecodePtr               := s2Fetch.ftqPtr
  predecode.io.req.fetchBlock.startPC := s2Fetch.startPC
  predecode.io.req.fetchBlock.end     := io.predecodeQueryResp.end
  predecode.io.req.ftbSlots           := io.predecodeQueryResp.ftbSlots
  predecode.io.req.inst               := s2Inst
  predecode.io.req.hasException       := s2HasException
  predecode.io.fire                   := s2Fire && !s2HasException
  predecode.io.flush                  := io.flush || (s2Fire && s2HasException)

  io.toIBuffer.bits.ftqPtr                    := s2Fetch.ftqPtr
  io.toIBuffer.bits.except                    := s2Except
  io.toIBuffer.bits.slots                     := Mux(s2HasException, 0.U.asTypeOf(s2Inst), s2Inst)
  io.toIBuffer.bits.slotInstEnd               := predecode.io.instEnd
  io.toIBuffer.bits.lastSlotOffset            := predecode.io.predecodeInfo.end.endOffset
  io.toFTQ.predecodeUpdate.valid              := s2Fire
  io.toFTQ.predecodeUpdate.bits.startPC       := s2Fetch.startPC
  io.toFTQ.predecodeUpdate.bits.preDecodeInfo := predecode.io.predecodeInfo
  predecodeRedirect                           := io.toFTQ.predecodeUpdate.valid && predecode.io.predecodeInfo.redirectValid
}
