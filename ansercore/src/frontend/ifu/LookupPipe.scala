// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu

import chisel3._
import chisel3.util._
import ansercore.FrontendMMUIO
import ansercore.mmu.MMUHelpers
import ansercore.frontend.{FTQLookup, FrontendExcept, FrontendHelper}
import ansercore.frontend.ftq.FTQPtr
import ansercore.frontend.ifu.icache._
import ansercore.frontend.ifu.wayLookupQueue.{WayLookupPacket, WayLookupProbeIO}

class LookupPipe extends IFUModule with HasICacheParameters with ICacheHelper with FrontendHelper with MMUHelpers {
  class LookupPipeIO extends IFUBundle with HasICacheParameters {
    val flush          = Input(Bool())
    val lookup         = Flipped(Decoupled(new FTQLookup))
    val bpuOverride    = Flipped(Valid(new FTQPtr))
    val cache          = new ICacheLookupIO
    val wayLookup      = Decoupled(new WayLookupPacket)
    val wayLookupProbe = new WayLookupProbeIO
    val mmu            = new FrontendMMUIO
  }
  val io = IO(new LookupPipeIO)

  def flushed(ptr: FTQPtr): Bool =
    io.flush || (io.bpuOverride.valid && ptr > io.bpuOverride.bits)

  val s1Ready = Wire(Bool())
  val s2Ready = Wire(Bool())

  // ----------------------- S0: read the tag set -----------------------//
  val s0Valid    = io.lookup.valid
  val s0CanGo    = io.cache.s0TagRead.ready
  val s0ValidOut = s0Valid && s0CanGo
  val s0PC       = io.lookup.bits.lookupPC
  val s0Vaddr    = getVaddr(s0PC)
  io.cache.s0TagRead.valid := io.lookup.valid && s1Ready
  io.cache.s0TagRead.bits  := getSetIndex(s0Vaddr)
  io.lookup.ready          := s1Ready && s0CanGo
  val s0Fire = io.lookup.fire

  // ----------------------- S1: translate the VPN ----------------------//
  val s1Valid    = RegEnable(s0ValidOut, false.B, s1Ready)
  val s1PC       = RegEnable(s0PC, s0Fire)
  val s1Vaddr    = getVaddr(s1PC)
  val s1FtqPtr   = RegEnable(io.lookup.bits.ftqPtr, s0Fire)
  val s1Flushed  = flushed(s1FtqPtr)
  val s1ValidOut = s1Valid && !s1Flushed
  val s1Fire     = s1ValidOut && s2Ready
  s1Ready                  := !s1Valid || s1Flushed || s2Ready
  io.cache.s1SetIdx        := getSetIndex(s1Vaddr)
  io.mmu.itlb.req.valid    := s1Fire
  io.mmu.itlb.req.bits.vpn := getVPN(s1Vaddr)
  io.cache.s1Fire          := s1Fire

  // ----------------------- S2: check access and resolve the way -------//
  val s2Valid   = RegEnable(s1Fire, false.B, s2Ready)
  val s2PC      = RegEnable(s1PC, s1Fire)
  val s2Vaddr   = getVaddr(s2PC)
  val s2FtqPtr  = RegEnable(s1FtqPtr, s1Fire)
  val s2Tlb     = io.mmu.itlb.resp
  val s2SetIdx  = getSetIndex(s2Vaddr)
  val s2Paddr   = Cat(s2Tlb.ppn, s2Vaddr(PageOffsetWidth - 1, 0))
  val s2Tag     = getTag(s2Paddr)
  val s2Flushed = io.flush

  io.cache.s2SetIdx := s2SetIdx
  io.mmu.pmp.pAddr  := s2Paddr
  io.mmu.pma.pAddr  := s2Paddr
  val s2AccessFault = s2Tlb.accessFault || !io.mmu.pmp.resp.allowFetch || !io.mmu.pma.resp.allowFetch
  val s2UsesCache   = !s2Tlb.pageFault && !s2AccessFault && io.mmu.pma.resp.cacheable && io.mmu.pma.resp.memory

  val s2TagHitWayOH   = VecInit(io.cache.s2Tags.map(entry => entry.valid && entry.tag === s2Tag)).asUInt
  val s2CacheHitWayOH = s2TagHitWayOH & ~io.cache.mshrProbe.reservedWayMask
  val s2CacheHit      = s2CacheHitWayOH.orR
  io.cache.mshrProbe.setIdx := s2SetIdx
  io.cache.mshrProbe.tag    := s2Tag
  val s2MshrHitWayOH = io.cache.mshrProbe.pendingLineWayOH
  val s2MshrHit      = s2MshrHitWayOH.orR
  val s2NeedsAlloc   = s2UsesCache && !s2CacheHit && !s2MshrHit

  val s2AllocWayOH = io.cache.s2AllocWayOH
  io.wayLookupProbe.setIdx := s2SetIdx
  io.wayLookupProbe.wayOH  := s2AllocWayOH
  val s2WayLookupBlocksReplacement = io.wayLookupProbe.conflict

  // Keep the bypass and allocation probe available to the Fetch S2 that can generate flush.
  io.cache.mshrAlloc.valid       := s2Valid && s2NeedsAlloc && !s2WayLookupBlocksReplacement && io.wayLookup.ready
  io.cache.mshrAlloc.bits.setIdx := s2SetIdx
  io.cache.mshrAlloc.bits.tag    := s2Tag
  io.cache.mshrAlloc.bits.wayOH  := s2AllocWayOH

  io.wayLookup.valid := s2Valid && (!s2NeedsAlloc || (!s2WayLookupBlocksReplacement && io.cache.mshrAlloc.ready))
  val s2WayOH = Mux(s2MshrHit, s2MshrHitWayOH, Mux(s2CacheHit, s2CacheHitWayOH, s2AllocWayOH))
  io.wayLookup.bits.wayLookupInfo.cacheInfo.vSetIdx := s2SetIdx
  io.wayLookup.bits.wayLookupInfo.cacheInfo.wayMask := s2WayOH
  io.wayLookup.bits.wayLookupInfo.itlbInfo.isNC     := !io.mmu.pma.resp.cacheable
  io.wayLookup.bits.wayLookupInfo.itlbInfo.isMMIO   := !io.mmu.pma.resp.memory
  io.wayLookup.bits.exceptInfo                      := Mux(
    s2Tlb.pageFault,
    FrontendExcept.pageFault,
    Mux(s2AccessFault, FrontendExcept.accessFault, FrontendExcept.none),
  )

  val s2Fire = io.wayLookup.fire
  s2Ready              := !s2Valid || s2Flushed || s2Fire
  io.cache.s2Hit.valid := s2Fire && !s2Flushed && s2UsesCache && s2CacheHit
  io.cache.s2Hit.bits  := s2CacheHitWayOH
}
