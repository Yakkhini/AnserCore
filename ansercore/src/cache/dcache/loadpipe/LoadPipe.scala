// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.loadpipe

import chisel3._
import chisel3.util._

import ansercore.Parameters
import ansercore.cache.dcache.{DCacheModule, MemoryOpConstants}

class LoadPipe(id: Int)(implicit p: Parameters) extends DCacheModule with MemoryOpConstants {
  require(id >= 0 && id < LoadPipelineWidth, s"LoadPipe id must be in [0, ${LoadPipelineWidth - 1}], got $id")

  val io = IO(new LoadPipeIO)

  // Register-based metadata is always ready. A tag write deasserts the tag read port's ready signal.
  assert(io.metaRead.ready, "meta read port must stay ready")

  val s1Ready = Wire(Bool())
  // As in XiangShan, S2 never backpressures S1.
  val s2Ready = true.B

  // S0: use the virtual set index to read all tags and metadata. Do not read data yet.
  io.tagRead.valid  := io.lsu.req.valid && s1Ready && io.metaRead.ready
  io.metaRead.valid := io.lsu.req.valid && s1Ready && io.tagRead.ready
  io.lsu.req.ready  := io.tagRead.ready && io.metaRead.ready && s1Ready

  io.tagRead.bits.idx    := getSetIndex(io.lsu.req.bits.vaddr)
  io.tagRead.bits.wayEn  := Fill(NumWays, 1.U(1.W))
  io.metaRead.bits.idx   := getSetIndex(io.lsu.req.bits.vaddr)
  io.metaRead.bits.wayEn := Fill(NumWays, 1.U(1.W))

  val s0Fire = io.lsu.req.fire
  val s0Bank = getBankIndex(io.lsu.req.bits.vaddr)

  // S1: compare the physical address with the returned tags and metadata, then decide whether to read data.
  val s1Valid = RegInit(false.B)
  val s1Req   = RegEnable(io.lsu.req.bits, s0Fire)
  val s1Is128 = RegEnable(io.lsu.is128Req, s0Fire)
  val s1PC    = RegEnable(io.lsu.s0_pc, s0Fire)
  val s1Bank  = RegEnable(s0Bank, s0Fire)

  val s1Kill          = io.lsu.s1_kill
  val s1Paddr         = io.lsu.s1_paddr
  val s1TagWay        = VecInit((0 until NumWays).map { w =>
    io.tagResp(w) === getPhysicalTag(s1Paddr) && io.metaResp(w).isValid
  }).asUInt
  val s1TagHit        = s1TagWay.orR
  val s1Meta          = Mux1H(s1TagWay, io.metaResp)
  val s1PrefetchWrite = s1Req.cmd === M_PFW
  // A tag hit suffices for loads and read prefetches. A permission upgrade also requires write access to hit.
  val s1Hit           = s1TagHit && (!s1PrefetchWrite || hasWritePermission(s1Meta.coh))
  val s1Upgrade       = s1TagHit && s1PrefetchWrite && !s1Hit
  // Only demand load hits read data. Prefetches return no data; misses and upgrades skip the read.
  val s1NeedData      = s1Valid && !s1Kill && s1Hit && !isPrefetch(s1Req.cmd)

  val s1BankOH   = UIntToOH(s1Bank, NumBanks)
  val s1BankMask = Mux(s1Is128, (s1BankOH << 1)(NumBanks - 1, 0) | s1BankOH, s1BankOH)

  io.bankedDataRead.valid         := s1NeedData && s2Ready
  io.bankedDataRead.bits.wayEn    := s1TagWay
  io.bankedDataRead.bits.addr     := s1Req.vaddr
  io.bankedDataRead.bits.addrDup  := s1Req.vaddr
  io.bankedDataRead.bits.bankMask := s1BankMask
  io.bankedDataRead.bits.kill     := s1Kill
  io.bankedDataRead.bits.lqIdx    := s1Req.lqIdx
  io.is128Req                     := s1Valid && s1Is128

  // A blocked read, including a write conflict, advances to S2 for replay rather than stalling S1.
  val s1BankConflict = io.bankedDataRead.valid && !io.bankedDataRead.fire
  val s1DataOK       = !s1NeedData || s1BankConflict || io.bankedDataRead.fire
  val s1Squash       = s1Valid && s1Kill
  val s1Go           = s1Valid && !s1Kill && s2Ready && s1DataOK
  io.lsu.s1_fast_replay := s1Go && s1BankConflict
  s1Ready               := !s1Valid || s1Squash || s1Go

  when(s0Fire)(s1Valid := true.B)
    .elsewhen(s1Squash || s1Go)(s1Valid := false.B)

  io.lsu.s1_disable_fast_wakeup := io.disableLoadFastWakeup || (s1Valid && !s1Kill && !s1Hit)

  assert(!s1Valid || s1Kill || PopCount(s1TagWay) <= 1.U, "tag should match at most one way")
  assert(
    !s1Valid || s1Kill || s1Req.cmd === M_XRD || s1Req.cmd === M_PFR || s1Req.cmd === M_PFW,
    "LoadPipe only accepts load and software prefetch",
  )
  assert(!s1Valid || !s1Is128 || s1Bank =/= (NumBanks - 1).U, "128-bit load must not cross a cache line")
  assert(
    !io.bankedDataRead.valid || io.bankConflict === !io.bankedDataRead.ready,
    "data conflict must be reported as not ready",
  )

  // S2: return hit data to the LSU. Issue missReq for a miss or insufficient permissions. Select a victim at refill.
  val s2Valid        = RegInit(false.B)
  val s2Req          = RegEnable(s1Req, s1Go)
  val s2Is128        = RegEnable(s1Is128, s1Go)
  val s2PC           = RegEnable(s1PC, s1Go)
  val s2Paddr        = RegEnable(s1Paddr, s1Go)
  val s2WayEn        = RegEnable(s1TagWay, s1Go)
  val s2Way          = RegEnable(OHToUInt(s1TagWay), s1Go)
  val s2Meta         = RegEnable(s1Meta, s1Go)
  val s2Hit          = RegEnable(s1Hit, s1Go)
  val s2TagHit       = RegEnable(s1TagHit, s1Go)
  val s2Upgrade      = RegEnable(s1Upgrade, s1Go)
  val s2BankConflict = RegEnable(s1BankConflict, s1Go)
  val s2NeedData     = RegEnable(s1NeedData && io.bankedDataRead.fire, s1Go)

  val s2Kill      = io.lsu.s2_kill
  val s2Prefetch  = isPrefetch(s2Req.cmd)
  // Decide only once. Killed requests generate neither a response nor a miss request.
  val s2Issue     = s2Valid && !s2Kill
  val s2BlockAddr = lineAddr(s2Paddr) // Query both queues by line address.

  io.wbqConflictCheck.valid := s2Issue && !s2Hit && !s2BankConflict
  io.wbqConflictCheck.bits  := s2BlockAddr
  io.uniqueOccupyValid      := s2Valid && s2Upgrade
  io.uniqueOccupySet        := Mux(io.uniqueOccupyValid, getSetIndex(s2Req.vaddr), 0.U)

  val wbBlock      = io.wbqBlockMissReq
  val occupyCancel = s2Upgrade && io.uniqueOccupyFail
  val sendMiss     = s2Issue && !s2Hit && !s2BankConflict && !wbBlock && !occupyCancel
  // Issue the S2 miss request.
  io.missReq.valid              := sendMiss
  io.missReq.bits.source        := Mux(s2Prefetch, SOFT_PREFETCH.U, LOAD_SOURCE.U)
  io.missReq.bits.cmd           := s2Req.cmd
  io.missReq.bits.addr          := s2BlockAddr
  io.missReq.bits.vaddr         := s2Req.vaddr
  io.missReq.bits.pc            := s2PC
  io.missReq.bits.lqIdx         := s2Req.lqIdx
  io.missReq.bits.fullOverwrite := false.B
  io.missReq.bits.wordIdx       := 0.U
  io.missReq.bits.amoData       := 0.U
  io.missReq.bits.amoMask       := 0.U
  io.missReq.bits.amoCmp        := 0.U
  io.missReq.bits.reqCoh        := s2Meta
  io.missReq.bits.id            := s2Req.id
  io.missReq.bits.scToUnique    := s2Upgrade
  io.missReq.bits.occupyWay     := Mux(s2Upgrade, s2WayEn, 0.U)
  io.missReq.bits.cancel        := false.B
  io.missReq.bits.storeData     := 0.U
  io.missReq.bits.storeMask     := 0.U

  val sendOK      = io.missReq.fire && io.missResp.handled
  val sendFail    = sendMiss && (!io.missReq.ready || !io.missResp.handled)
  val respReplay  =
    s2Issue && !s2Prefetch && (s2BankConflict || (!s2Hit && (wbBlock || occupyCancel || sendFail)))
  val respHit     = s2Issue && s2Hit && !s2BankConflict
  val respHandled = sendOK
  // If MissArb selected another request, do not forward its MSHR ID from missResp.
  val respId      = Mux(io.missReq.fire, io.missResp.id, 0.U)

  val lowWord  = io.bankedDataResp(0).data(s2Way)
  val highWord = io.bankedDataResp(1).data(s2Way)
  val shifted  = (Cat(highWord, lowWord) >> Cat(s2Req.vaddr(BankOffsetBits - 1, 0), 0.U(3.W)))(BankWordBits - 1, 0)
  val hitData  = Mux(s2Is128, shifted, lowWord)

  io.lsu.resp.valid                        := s2Valid && !s2Kill
  io.lsu.resp.bits.data                    := Mux(respHit && !s2Prefetch, hitData, 0.U)
  io.lsu.resp.bits.id                      := s2Req.id
  io.lsu.resp.bits.miss                    := respHandled
  io.lsu.resp.bits.replay                  := respReplay
  io.lsu.resp.bits.need_fast_replay        := respReplay && (s2BankConflict || sendFail)
  io.lsu.resp.bits.replayCarry.valid       := respReplay && s2BankConflict
  io.lsu.resp.bits.replayCarry.real_way_en := s2WayEn
  io.lsu.resp.bits.mshr_id                 := respId
  io.lsu.resp.bits.handled                 := respHandled
  io.lsu.resp.bits.real_miss               := respHandled && !s2TagHit
  io.lsu.resp.bits.replacementUpdated      := respHit

  io.replaceAccess.valid    := io.lsu.resp.fire && respHit
  io.replaceAccess.bits.set := getSetIndex(s2Req.vaddr)
  io.replaceAccess.bits.way := s2Way

  // A killed load produces no response but must vacate S2 before the next S1 request arrives.
  val s2Leave = s2Kill || io.lsu.resp.fire
  when(s1Go)(s2Valid := true.B)
    .elsewhen(s2Valid && s2Leave)(s2Valid := false.B)

  assert(!(io.lsu.resp.valid && !io.lsu.resp.ready), "lsu should be ready in s2")
  assert(s1Ready && s2Ready, "load pipeline should never be blocked")

  assert(!(io.lsu.resp.valid && respHit && respReplay), "hit and replay are mutually exclusive")
  assert(!(io.lsu.resp.valid && respHit && respHandled), "hit and accept are mutually exclusive")
  assert(!(io.lsu.resp.valid && respReplay && respHandled), "replay and accept are mutually exclusive")
  assert(!s2Valid || !s2NeedData || s2Hit, "data is read only for a hitting load")
  io.busy := s1Valid || s2Valid
}
