// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.mainpipe

import chisel3._
import chisel3.util._
import anserl2.compactchi._

import ansercore.Parameters
import ansercore.cache.dcache.{AtomicResp, DCacheModule, LQPtr, MemoryOpConstants, MetaState}
import ansercore.cache.dcache.array.MetaData
import ansercore.cache.dcache.writebackqueue.{WbChiResp, WbOpcode}

class MainPipe(implicit p: Parameters) extends DCacheModule with MemoryOpConstants {
  val io = IO(new MainPipeIO)

  // TODO:the configuration for replacement algorithm selection will be performed here in the future
  val plru = Module(new DCachePLRU)

  // Only the low set bits index the physical page. The upper bits are virtual aliases, not physical address bits.
  def victimAddr(tag: UInt, set: UInt): UInt = {
    val inPageBits = SetBits - TagAliasBits
    if (inPageBits == 0) Cat(tag(TagBits - 1, 0), 0.U(BlockOffsetBits.W))
    else Cat(tag(TagBits - 1, 0), set(inPageBits - 1, 0), 0.U(BlockOffsetBits.W))
  }

  def snpWantsData(op: UInt, coh: UInt, need: Bool): Bool = {
    val ud = coh === MetaState.UD
    MuxLookup(op, false.B)(
      Seq(
        CompactCHIOpcode.Snp.SnpMakeInvalid -> false.B,
        CompactCHIOpcode.Snp.SnpToInvalid   -> (ud || need),
        CompactCHIOpcode.Snp.SnpToShared    -> ud,
        CompactCHIOpcode.Snp.SnpToClean     -> ud,
      )
    )
  }

  def snpNextCoh(op: UInt, coh: UInt): UInt =
    MuxLookup(op, MetaState.I)(
      Seq(
        CompactCHIOpcode.Snp.SnpMakeInvalid -> MetaState.I,
        CompactCHIOpcode.Snp.SnpToInvalid   -> MetaState.I,
        CompactCHIOpcode.Snp.SnpToShared    -> MetaState.SC,
        CompactCHIOpcode.Snp.SnpToClean     -> Mux(coh === MetaState.UD, MetaState.UC, coh),
      )
    )

  def idxAddr(paddr: UInt, set: UInt): UInt =
    Cat(paddr(PAddrBits - 1, UntagBits), set(SetBits - 1, 0), paddr(BlockOffsetBits - 1, 0))

  def bankSlice(mask: UInt, bank: Int): UInt =
    mask(BankWordBytes * bank + BankWordBytes - 1, BankWordBytes * bank)

  def partialBanks(mask: UInt): UInt =
    VecInit((0 until NumBanks).map { b =>
      val slice = bankSlice(mask, b)
      slice.orR && !slice.andR
    }).asUInt

  def touchBanks(mask: UInt): UInt =
    VecInit((0 until NumBanks).map(b => bankSlice(mask, b).orR)).asUInt

  def mergeWord(old: UInt, neu: UInt, mask: UInt): UInt = {
    val bytes = (0 until BankWordBytes).map { i =>
      Mux(mask(i), neu(8 * i + 7, 8 * i), old(8 * i + 7, 8 * i))
    }
    Cat(bytes.reverse)
  }

  def lineToWords(line: UInt): Vec[UInt] =
    VecInit((0 until NumBanks).map(b => line(BankWordBits * b + BankWordBits - 1, BankWordBits * b)))

  def wordsToLine(words: Vec[UInt]): UInt =
    Cat(words.reverse)

  // Convert local metadata to CHI Resp. Encode dirty ownership with passDirty because CHI has no separate UD code.
  def metaToChi(meta: UInt): UInt =
    Mux(
      meta === MetaState.SC,
      WbChiResp.SC,
      Mux(meta === MetaState.UC || meta === MetaState.UD, WbChiResp.UC, WbChiResp.I),
    )

  def mergeLine(base: UInt, store: UInt, mask: UInt): UInt = {
    val bytes = (0 until BlockBytes).map { i =>
      Mux(mask(i), store(8 * i + 7, 8 * i), base(8 * i + 7, 8 * i))
    }
    Cat(bytes.reverse)
  }

  val s1Valid = RegInit(false.B)
  val s2Valid = RegInit(false.B)
  val s3Valid = RegInit(false.B)
  val s1Hold  = Reg(new MainPipeHold)
  val s2Hold  = Reg(new MainPipeHold)
  val s3Hold  = Reg(new MainPipeHold)

  val s1Ready = Wire(Bool())
  val s2Ready = Wire(Bool())
  val s3Ready = Wire(Bool())
  val s1Fire  = Wire(Bool())
  val s2Fire  = Wire(Bool())
  val s3Done  = Wire(Bool())

  def setBlocked(set: UInt): Bool =
    (s1Valid && s1Hold.set === set) ||
      (s2Valid && s2Hold.set === set) ||
      (s3Valid && s3Hold.set === set)

  val probeSet  = dcacheSet(io.probe.bits.tagAlias, io.probe.bits.addr)
  val refillSet = getSetIndex(io.refill.bits.vaddr)
  val storeSet  = getSetIndex(io.store.bits.vaddr)
  val atomicSet = getSetIndex(io.atomic.bits.vaddr)
  val portFree  = io.tagRead.ready && io.metaRead.ready && s1Ready

  val probeCan  = !setBlocked(probeSet) && portFree
  val refillCan = !setBlocked(refillSet) && portFree
  val storeCan  = !setBlocked(storeSet) && portFree
  val atomicCan = !setBlocked(atomicSet) && portFree

  io.probe.ready  := probeCan
  // Refills for different sets can occupy S1, S2 and S3 concurrently. setBlocked rejects same-set conflicts.
  io.refill.ready := refillCan && !(io.probe.valid && probeCan)
  io.store.ready  := storeCan && !(io.probe.valid && probeCan) && !(io.refill.valid && refillCan)
  io.atomic.ready := atomicCan && !(io.probe.valid && probeCan) &&
    !(io.refill.valid && refillCan) && !(io.store.valid && storeCan)

  val s0Fire = io.probe.fire || io.refill.fire || io.store.fire || io.atomic.fire
  val s0Set  = Mux(io.probe.fire, probeSet, Mux(io.refill.fire, refillSet, Mux(io.store.fire, storeSet, atomicSet)))

  io.tagRead.valid       := s0Fire
  io.tagRead.bits.idx    := s0Set
  io.tagRead.bits.wayEn  := Fill(NumWays, 1.U)
  io.metaRead.valid      := s0Fire
  io.metaRead.bits.idx   := s0Set
  io.metaRead.bits.wayEn := Fill(NumWays, 1.U)

  def fillCommon(hold: MainPipeHold, req: MainPipeReq, set: UInt, src: UInt): Unit = {
    hold.src        := src
    hold.cmd        := req.cmd
    hold.vaddr      := req.vaddr
    hold.addr       := req.addr
    hold.set        := set
    hold.id         := req.id
    hold.missId     := req.missId
    hold.pc         := req.pc
    hold.storeData  := 0.U
    hold.storeMask  := 0.U
    hold.wordIdx    := req.wordIdx
    hold.amoData    := req.amoData
    hold.amoMask    := req.amoMask
    hold.amoCmp     := req.amoCmp
    hold.probeOp    := req.probeOp
    hold.needData   := req.needData
    hold.snpTxnId   := req.snpTxnId
    hold.replaceWay := req.replaceWay
  }

  when(io.probe.fire) {
    fillCommon(s1Hold, io.probe.bits, probeSet, MainPipeSrc.PROBE)
  }.elsewhen(io.refill.fire) {
    fillCommon(s1Hold, io.refill.bits, refillSet, MainPipeSrc.REFILL)
  }.elsewhen(io.store.fire) {
    s1Hold.src        := MainPipeSrc.STORE
    s1Hold.cmd        := io.store.bits.cmd
    s1Hold.vaddr      := io.store.bits.vaddr
    s1Hold.addr       := io.store.bits.addr
    s1Hold.set        := storeSet
    s1Hold.id         := io.store.bits.id
    s1Hold.missId     := 0.U
    s1Hold.pc         := 0.U
    s1Hold.storeData  := io.store.bits.data
    s1Hold.storeMask  := io.store.bits.mask
    s1Hold.wordIdx    := 0.U
    s1Hold.amoData    := 0.U
    s1Hold.amoMask    := 0.U
    s1Hold.amoCmp     := 0.U
    s1Hold.probeOp    := 0.U
    s1Hold.needData   := false.B
    s1Hold.snpTxnId   := 0.U
    s1Hold.replaceWay := 0.U
  }.elsewhen(io.atomic.fire) {
    val req = io.atomic.bits
    s1Hold         := 0.U.asTypeOf(new MainPipeHold)
    s1Hold.src     := MainPipeSrc.ATOMIC
    s1Hold.cmd     := req.cmd
    s1Hold.addr    := req.addr
    s1Hold.vaddr   := req.vaddr
    s1Hold.set     := atomicSet
    s1Hold.wordIdx := req.word_idx
    s1Hold.amoData := req.amoData
    s1Hold.amoMask := req.amoMask
    s1Hold.amoCmp  := req.amoCmp
  }

  // S1: tags and metadata arrive one cycle after S0 fires. On a stall, use the latched values instead of rereading.
  val s1First = RegNext(s0Fire, false.B)
  val s1Tag   = Reg(Vec(NumWays, UInt(TagBits.W)))
  val s1Meta  = Reg(Vec(NumWays, new MetaData))
  when(s1First) {
    s1Tag  := io.tagResp
    s1Meta := io.metaResp
  }
  val tagNow  = Mux(s1First, io.tagResp, s1Tag)
  val metaNow = Mux(s1First, io.metaResp, s1Meta)

  // Give the S2 upgrade priority on the sole reservation port. Declare it before victim selection.
  val s2Hit         = Reg(Bool())
  val s2Way         = Reg(UInt(WayBits.W))
  val s2Coh         = Reg(UInt(2.W))
  val s2StoreNow    = s2Valid && s2Hold.src === MainPipeSrc.STORE
  val s2AtomicNow   = s2Valid && s2Hold.src === MainPipeSrc.ATOMIC
  val s2SCNow       = s2AtomicNow && s2Hold.cmd === M_XSC
  val s2WriteHitNow = s2Hit && hasWritePermission(s2Coh)
  val s2Upgrade     = (s2StoreNow && s2Hit && s2Coh === MetaState.SC) ||
    (s2AtomicNow && !s2SCNow && s2Hit && !s2WriteHitNow)

  val hitOh    = VecInit((0 until NumWays).map { w =>
    tagNow(w) === getPhysicalTag(s1Hold.addr) && metaNow(w).isValid
  }).asUInt
  val s1Hit    = hitOh.orR
  val hitWay   = OHToUInt(hitOh)
  val hitMeta  = Mux1H(Mux(s1Hit, hitOh, 1.U(NumWays.W)), metaNow)
  val hitCoh   = hitMeta.coh
  val hitWrite = s1Hit && hasWritePermission(hitCoh)

  val isStore1   = s1Valid && s1Hold.src === MainPipeSrc.STORE
  val isAtomic1  = s1Valid && s1Hold.src === MainPipeSrc.ATOMIC
  val isProbe1   = s1Valid && s1Hold.src === MainPipeSrc.PROBE
  val isRefill1  = s1Valid && s1Hold.src === MainPipeSrc.REFILL
  val isLr1      = isAtomic1 && s1Hold.cmd === M_XLR
  val isSc1      = isAtomic1 && s1Hold.cmd === M_XSC
  val isCas1     = isAtomic1 && isAMOCAS(s1Hold.cmd)
  val isAlu1     = isAtomic1 && (isAMOLogical(s1Hold.cmd) || isAMOArithmetic(s1Hold.cmd))
  val fullStore1 = isStore1 && s1Hold.storeMask.andR

  val emptyOh      = VecInit((0 until NumWays).map { w =>
    !metaNow(w).isValid
  }).asUInt
  val specValid    = s1Hold.replaceWay.orR
  val specWay      = OHToUInt(Mux(specValid, s1Hold.replaceWay, 1.U(NumWays.W)))
  val specEmpty    = specValid && emptyOh(specWay)
  val useSpecified = isRefill1 && !s1Hit && specEmpty
  val useEmpty     = isRefill1 && !s1Hit && !useSpecified && emptyOh.orR
  val emptyWay     = PriorityEncoder(emptyOh)
  val needSearch   = isRefill1 && !s1Hit && !useSpecified && !useEmpty
  plru.io.querySet := s1Hold.set
  val plruWay = plru.io.victim

  val occupyStall = s1Valid && needSearch && s2Upgrade && s2Hold.set =/= s1Hold.set
  io.occupySet.valid := s2Upgrade || (s1Valid && needSearch && !occupyStall)
  io.occupySet.bits  := Mux(s2Upgrade, s2Hold.set, s1Hold.set)
  val occupyMask = Mux(s1Valid && needSearch && !occupyStall, io.occupyWay, 0.U(NumWays.W))

  val skipVictim  = RegInit(0.U(NumWays.W))
  val eligible    = VecInit((0 until NumWays).map { w =>
    metaNow(w).isValid && !occupyMask(w) && !skipVictim(w)
  }).asUInt
  val hasEligible = eligible.orR
  val plruOk      = hasEligible && eligible(plruWay)
  val victimWay   = Mux(plruOk, plruWay, PriorityEncoder(eligible))
  val replacing   = needSearch && hasEligible && !occupyStall
  val chosenWay1  = Mux(s1Hit, hitWay, Mux(useSpecified, specWay, Mux(useEmpty, emptyWay, victimWay)))
  val victimCoh   = metaNow(chosenWay1).coh
  val victimPaddr = victimAddr(tagNow(chosenWay1), s1Hold.set)
  io.replaceQuery.valid := s1Valid && replacing
  io.replaceQuery.bits  := victimPaddr
  val blocked = io.replaceQuery.valid && io.replaceBlock
  when(s0Fire) {
    skipVictim := 0.U
  }.elsewhen(blocked) {
    skipVictim := skipVictim | UIntToOH(victimWay, NumWays)
  }

  val giveUp      = needSearch && !occupyStall && !hasEligible
  val canInstall1 = !isRefill1 || s1Hit || useSpecified || useEmpty || (replacing && !blocked)
  val willReplace = replacing && !blocked
  val suggest1    = giveUp

  val probeNeed1     = isProbe1 && s1Hit &&
    snpWantsData(s1Hold.probeOp, hitCoh, s1Hold.needData)
  val storeNeed1     = isStore1 && hitWrite && !fullStore1 && partialBanks(s1Hold.storeMask).orR
  val atomicNeed1    = hitWrite && (isLr1 || isSc1 || isCas1 || isAlu1)
  val twoBanks1      = isAMOCASQ(s1Hold.cmd) || s1Hold.amoMask(QuadWordBytes - 1, BankWordBytes).orR
  val atomicBanks1   = UIntToOH(s1Hold.wordIdx, NumBanks) |
    Mux(twoBanks1, UIntToOH(s1Hold.wordIdx +% 1.U, NumBanks), 0.U(NumBanks.W))
  val victimNeedData = willReplace && victimCoh === MetaState.UD
  val s1PickStall    = occupyStall || blocked
  val s1NeedData     = !s1PickStall && (storeNeed1 || probeNeed1 || atomicNeed1 || victimNeedData)
  val s1BankMask     = Mux(
    victimNeedData || isProbe1,
    Fill(NumBanks, 1.U),
    Mux(isStore1, partialBanks(s1Hold.storeMask), atomicBanks1),
  )

  io.dataRead.valid         := s1Valid && s1NeedData && s2Ready
  io.dataRead.bits.addr     := idxAddr(s1Hold.addr, s1Hold.set)
  io.dataRead.bits.wayEn    := UIntToOH(chosenWay1, NumWays)
  io.dataRead.bits.bankMask := s1BankMask
  val s1DataOK = !s1NeedData || io.dataRead.ready
  s1Fire  := s1Valid && s2Ready && s1DataOK && !s1PickStall
  s1Ready := !s1Valid || s1Fire

// ************************************* S2 ************************************* //

  val s2NeedData     = Reg(Bool())
  val s2CanInstall   = Reg(Bool())
  val s2Suggest      = Reg(Bool())
  val s2SuggestWay   = Reg(UInt(WayBits.W))
  val s2Replace      = Reg(Bool())
  val s2ReplaceDirty = Reg(Bool())
  val s2ReplaceAddr  = Reg(UInt(PAddrBits.W))
  val s2Got          = RegInit(false.B)
  val s2Line         = Reg(Vec(NumBanks, Vec(NumWays, UInt(BankWordBits.W))))

  when(s1Fire) {
    s2Hold         := s1Hold
    s2Hit          := s1Hit
    s2Way          := chosenWay1
    s2Coh          := Mux(s1Hit, hitCoh, MetaState.I)
    s2NeedData     := s1NeedData
    s2CanInstall   := canInstall1
    s2Suggest      := suggest1
    s2SuggestWay   := plruWay
    s2Replace      := willReplace
    s2ReplaceDirty := victimCoh === MetaState.UD
    s2ReplaceAddr  := victimPaddr
    s2Got          := false.B
  }.elsewhen(io.dataResp.valid && s2Valid && s2NeedData && !s2Fire) {
    s2Line := io.dataResp.bits.data
    s2Got  := true.B
  }

  val dataNow = Mux(io.dataResp.valid, io.dataResp.bits.data, s2Line)

  val s2Store     = s2Valid && s2Hold.src === MainPipeSrc.STORE
  val s2Atomic    = s2Valid && s2Hold.src === MainPipeSrc.ATOMIC
  val s2Refill    = s2Valid && s2Hold.src === MainPipeSrc.REFILL
  val s2SC        = s2Atomic && s2Hold.cmd === M_XSC
  val s2WriteHit  = s2Hit && hasWritePermission(s2Coh)
  val s2NeedMiss  = (s2Store && !s2WriteHit) || (s2Atomic && !s2SC && !s2WriteHit)
  val upgradeFail = s2Upgrade && io.occupyFail

  io.wbQuery.valid := s2NeedMiss
  io.wbQuery.bits  := lineAddr(s2Hold.addr)
  val wbBlocked = s2NeedMiss && io.wbBlock
  val sendMiss  = s2NeedMiss && !upgradeFail && !wbBlocked

  io.missReq.valid              := sendMiss
  io.missReq.bits.source        := Mux(s2Store, STORE_SOURCE.U, AMO_SOURCE.U)
  io.missReq.bits.cmd           := s2Hold.cmd
  io.missReq.bits.addr          := lineAddr(s2Hold.addr)
  io.missReq.bits.vaddr         := s2Hold.vaddr
  io.missReq.bits.pc            := s2Hold.pc
  io.missReq.bits.lqIdx         := 0.U.asTypeOf(new LQPtr)
  io.missReq.bits.fullOverwrite := s2Hold.storeMask.andR
  io.missReq.bits.wordIdx       := s2Hold.wordIdx
  io.missReq.bits.amoData       := s2Hold.amoData
  io.missReq.bits.amoMask       := s2Hold.amoMask
  io.missReq.bits.amoCmp        := s2Hold.amoCmp
  io.missReq.bits.reqCoh.coh    := Mux(s2Hit, s2Coh, MetaState.I)
  io.missReq.bits.id            := s2Hold.id
  io.missReq.bits.scToUnique    := s2Upgrade
  io.missReq.bits.occupyWay     := Mux(s2Upgrade, UIntToOH(s2Way), 0.U)
  io.missReq.bits.cancel        := false.B
  io.missReq.bits.storeData     := s2Hold.storeData
  io.missReq.bits.storeMask     := s2Hold.storeMask

  val missAccepted     = io.missReq.fire && io.missResp.handled
  // If MissQueue rejects a store, hold S2 until the store buffer accepts the replay.
  val storeNeedReplay  = s2Store && s2NeedMiss && !missAccepted
  // An occupyFail must vacate S2 so that a refill for the same set can enter.
  // A matching MSHR cannot merge an atomic, so waiting for handled would stall forever.
  // wbBlock suppresses sendMiss, not a replay trigger. If unrelated misses fill the queue, sameAddr is low; wait.
  val sameAddrReject   = sendMiss && !io.missResp.handled && io.missResp.sameAddr
  val atomicNeedReplay = s2Atomic && (upgradeFail || sameAddrReject)
  io.storeReplay.valid       := storeNeedReplay
  io.storeReplay.bits.miss   := false.B
  io.storeReplay.bits.replay := true.B
  io.storeReplay.bits.id     := s2Hold.id
  // S3 completions and retries take priority. Only the stage whose response enters the buffer may advance.

  // ************************************* S3 ************************************* //

  val respQ = Module(new Queue(new AtomicResp, 1))
  io.atomicResp <> respQ.io.deq
  val s3Respond   = Wire(Bool())
  val s2Replay    = atomicNeedReplay && !s3Respond
  val s3RespFire  = s3Respond && respQ.io.enq.fire
  val storeLeave  = s2Store && s2NeedMiss && (missAccepted || io.storeReplay.fire)
  val atomicLeave = s2Atomic && s2NeedMiss && (missAccepted || (s2Replay && respQ.io.enq.fire))
  val missLeave   = storeLeave || atomicLeave

  val dataOk2      = !s2NeedData || s2Got || io.dataResp.valid
  val refillReady2 = !s2Refill || io.refillInfo.valid
  val wantS3       = s2Valid && !s2NeedMiss && dataOk2 && refillReady2
  s2Fire := wantS3 && s3Ready
  val s2Done = s2Fire || missLeave
  s2Ready := !s2Valid || s2Done

  io.mainPipeInfo.s2Refill := s2Refill
  io.mainPipeInfo.s2Wait   := s2Refill && !io.refillInfo.valid
  io.mainPipeInfo.s2MissId := s2Hold.missId

  val s3Hit          = Reg(Bool())
  val s3Way          = Reg(UInt(WayBits.W))
  val s3Coh          = Reg(UInt(2.W))
  val s3CanInstall   = Reg(Bool())
  val s3Suggest      = Reg(Bool())
  val s3SuggestWay   = Reg(UInt(WayBits.W))
  val s3Replace      = Reg(Bool())
  val s3ReplaceDirty = Reg(Bool())
  val s3ReplaceAddr  = Reg(UInt(PAddrBits.W))
  val s3Word         = Reg(Vec(NumBanks, UInt(BankWordBits.W)))
  val s3Refill       = Reg(new MainPipeRefillInfo)
  val sent           = RegInit(VecInit(Seq.fill(S3Channel.Count)(false.B)))

  when(s2Fire) {
    s3Hold         := s2Hold
    s3Hit          := s2Hit
    s3Way          := s2Way
    s3Coh          := s2Coh
    s3CanInstall   := s2CanInstall
    s3Suggest      := s2Suggest
    s3SuggestWay   := s2SuggestWay
    s3Replace      := s2Replace
    s3ReplaceDirty := s2ReplaceDirty
    s3ReplaceAddr  := s2ReplaceAddr
    for (b <- 0 until NumBanks) {
      s3Word(b) := dataNow(b)(s2Way)
    }
    when(s2Hold.src === MainPipeSrc.REFILL) {
      s3Refill := io.refillInfo.bits
    }
    sent.foreach(_ := false.B)
  }.otherwise {
    when(io.tagWrite.fire)(sent(S3Channel.Tag)                                            := true.B)
    when(io.metaWrite.fire)(sent(S3Channel.Meta)                                          := true.B)
    when(io.dataWrite.fire)(sent(S3Channel.Data)                                          := true.B)
    when(io.wbReq.fire && !sent(S3Channel.FirstWriteBack))(sent(S3Channel.FirstWriteBack) := true.B)
    when(io.wbReq.fire && sent(S3Channel.FirstWriteBack))(sent(S3Channel.SecondWriteBack) := true.B)
    when(io.probeResp.fire)(sent(S3Channel.ProbeResponse)                                 := true.B)
    when(s3RespFire)(sent(S3Channel.AtomicResponse)                                       := true.B)
    when(io.storeHit.fire)(sent(S3Channel.StoreHit)                                       := true.B)
  }

  val s3Store     = s3Valid && s3Hold.src === MainPipeSrc.STORE
  val s3Atomic    = s3Valid && s3Hold.src === MainPipeSrc.ATOMIC
  val s3Probe     = s3Valid && s3Hold.src === MainPipeSrc.PROBE
  val s3RefillReq = s3Valid && s3Hold.src === MainPipeSrc.REFILL
  val s3LR        = s3Atomic && s3Hold.cmd === M_XLR
  val s3SC        = s3Atomic && s3Hold.cmd === M_XSC
  val s3CAS       = s3Atomic && isAMOCAS(s3Hold.cmd)
  val s3ALU       = s3Atomic && (isAMOLogical(s3Hold.cmd) || isAMOArithmetic(s3Hold.cmd))
  val s3WriteHit  = s3Hit && hasWritePermission(s3Coh)

  val lrscAddr    = Reg(UInt(PAddrBits.W))
  val lrscCount   = RegInit(0.U(LRSC.CounterBits.W))
  val lineMatch   = lineAddr(s3Hold.addr) === lrscAddr
  // Sample the reservation on entry to S3. The counter keeps running during stalls but must not change this SC result.
  val s3First     = RegNext(s2Fire, false.B)
  val resvValid   = lrscCount > LRSC.ExpiryThreshold.U
  val s3ResvValid = Mux(s3First, resvValid, RegEnable(resvValid, s3First))
  val scOk        = s3SC && s3WriteHit && lineMatch && s3ResvValid

  val bank0     = s3Hold.wordIdx
  val bank1     = s3Hold.wordIdx +% 1.U
  // Atomic hits use the old array word. Refill atomics use the incoming line without reading the array.
  val old0      = Wire(UInt(BankWordBits.W))
  val old1      = Wire(UInt(BankWordBits.W))
  val twoBanks3 = isAMOCASQ(s3Hold.cmd) || s3Hold.amoMask(QuadWordBytes - 1, BankWordBytes).orR
  // Compute only the bank selected by wordIdx. Merge the other AMOCAS.Q bank using its mask below.
  val amoALU    = Module(new AMOALU(BankWordBits))
  amoALU.io.cmd  := s3Hold.cmd
  amoALU.io.lhs  := old0
  amoALU.io.rhs  := s3Hold.amoData(BankWordBits - 1, 0)
  amoALU.io.mask := s3Hold.amoMask(BankWordBytes - 1, 0)

  val old128      = Cat(old1, old0)
  val casMismatch = ((old128 ^ s3Hold.amoCmp) & FillInterleaved(8, s3Hold.amoMask)).orR

  val probeNew       = snpNextCoh(s3Hold.probeOp, s3Coh)
  val probeWriteMeta = s3Probe && s3Hit && probeNew =/= s3Coh
  val probeNeedWb    = s3Probe && s3Hit &&
    snpWantsData(s3Hold.probeOp, s3Coh, s3Hold.needData)

  io.pendingSnoop.valid := s3RefillReq
  io.pendingSnoop.bits  := s3Hold.missId
  val pendInv      = s3RefillReq && io.pendingInvalidate
  val rawRefillCoh = Mux(!s3Refill.retUnique, MetaState.SC, Mux(s3Refill.passDirty, MetaState.UD, MetaState.UC))
  val refillCoh    = Mux(pendInv, MetaState.I, rawRefillCoh)
  val refillLine   = mergeLine(s3Refill.data, s3Refill.storeData, s3Refill.storeMask)
  val refillWords  = lineToWords(refillLine)
  old0 := Mux(s3RefillReq, refillWords(bank0), s3Word(bank0))
  old1 := Mux(s3RefillReq, refillWords(bank1), s3Word(bank1))
  val cmdIsLr      = s3Hold.cmd === M_XLR
  val cmdIsCas     = isAMOCAS(s3Hold.cmd)
  val cmdIsAlu     = isAMOLogical(s3Hold.cmd) || isAMOArithmetic(s3Hold.cmd)
  // A shared refill cannot accept a merged store. Write back the merged data instead of installing the line.
  val sharedStore  = s3RefillReq && s3Refill.storeMask.orR && !s3Refill.retUnique
  val refillErr    = s3RefillReq && s3Refill.error
  val doInstall    = s3RefillReq && s3CanInstall && !pendInv && !sharedStore && !refillErr
  // Once the miss is accepted, AtomicsUnit does not retry. The refill carries the original command to completion here.
  val refillOp     = doInstall && s3Refill.retUnique && (cmdIsLr || cmdIsCas || cmdIsAlu)
  val casFail      = (s3CAS || (refillOp && cmdIsCas)) && casMismatch
  val refillMutate = refillOp && (cmdIsAlu || (cmdIsCas && !casFail))
  val refillStore  = doInstall && s3Refill.storeMask.orR
  val installCoh   = Mux(refillMutate || refillStore, MetaState.UD, refillCoh)
  val dirtyRefill  = s3Refill.passDirty || s3Refill.storeMask.orR
  // Hand dirty shared data to WriteBackQueue before installing SC locally. L1 cannot retain SD.
  val sharedDirty  = s3RefillReq && !s3Refill.retUnique && dirtyRefill && !refillErr
  // SnpMakeInvalid discards the data. Do not issue another WriteBackFull for pendingInvalidate.
  val refillWb     = !pendInv && (sharedDirty || (sharedStore && dirtyRefill && !refillErr))

  val storeBanks  = Mux(s3Hold.storeMask.andR, Fill(NumBanks, 1.U), touchBanks(s3Hold.storeMask))
  val storeWords  = Wire(Vec(NumBanks, UInt(BankWordBits.W)))
  for (b <- 0 until NumBanks) {
    val neu      = s3Hold.storeData(BankWordBits * b + BankWordBits - 1, BankWordBits * b)
    val fullBank = bankSlice(s3Hold.storeMask, b).andR
    storeWords(b) := Mux(fullBank, neu, mergeWord(s3Word(b), neu, bankSlice(s3Hold.storeMask, b)))
  }
  val doStoreData = s3Store && storeBanks.orR
  val doStoreMeta = s3Store && doStoreData && s3Coh =/= MetaState.UD

  val atomicLow    = mergeWord(old0, s3Hold.amoData(BankWordBits - 1, 0), s3Hold.amoMask(BankWordBytes - 1, 0))
  val atomicHigh   = mergeWord(
    old1,
    s3Hold.amoData(QuadWordBits - 1, BankWordBits),
    s3Hold.amoMask(QuadWordBytes - 1, BankWordBytes),
  )
  val atomicWords  = VecInit((0 until NumBanks).map { b =>
    val is0      = b.U === bank0
    val is1      = b.U === bank1
    val touched  = is0 || (is1 && twoBanks3)
    val base     = Mux(s3RefillReq, refillWords(b), s3Word(b))
    val useAlu   = is0 && (s3ALU || (refillMutate && cmdIsAlu))
    val useMerge = touched && !useAlu &&
      (scOk || ((s3CAS || (refillMutate && cmdIsCas)) && !casFail))
    Mux(useAlu, amoALU.io.out, Mux(useMerge, Mux(is0, atomicLow, atomicHigh), base))
  })
  val pairBanks    = UIntToOH(bank0, NumBanks) |
    Mux(twoBanks3, UIntToOH(bank1, NumBanks), 0.U(NumBanks.W))
  // Arithmetic and logical operations write only wordIdx. CAS and SC can span two banks without a second ALU.
  val atomicBanks  =
    Mux(s3ALU, UIntToOH(bank0, NumBanks), Mux((s3CAS && !casFail) || scOk, pairBanks, 0.U(NumBanks.W)))
  val doAtomicData = s3Atomic && atomicBanks.orR
  val doAtomicMeta = doAtomicData && s3Coh =/= MetaState.UD

  val doTag           = doInstall
  val doMeta          = probeWriteMeta || doStoreMeta || doAtomicMeta || doInstall
  val doData          = doStoreData || doAtomicData || doInstall
  // All probes use this port: hits with data, misses and hits without data.
  // WriteBackQueue sends dataless SnpResp messages on TXRSP.
  val keepShared      = sharedDirty && doInstall
  // Write back a victim only when replacing it. An error or final state I leaves the old line intact.
  val victimWb        = s3Replace && doInstall
  val lineWb          = refillWb
  val doWb1           = s3Probe || victimWb || lineWb
  val doWb2           = victimWb && lineWb
  val doProbeResp     = s3Probe
  val doAtomicResp    = s3Atomic || refillOp
  val refillAtomicCmd = s3RefillReq && (cmdIsLr || cmdIsCas || cmdIsAlu)
  val downgraded      = doInstall && !s3Refill.retUnique
  // With no legal victim, the MSHR retries via waitVictim. Replaying the atomic could block that refill.
  val doS3Replay      = refillAtomicCmd && (refillErr || pendInv || downgraded)

  val writeWords =
    Mux(s3RefillReq, Mux(refillMutate, atomicWords, refillWords), Mux(s3Store, storeWords, atomicWords))
  val writeBanks = Mux(s3RefillReq, Fill(NumBanks, doInstall), Mux(s3Store, storeBanks, atomicBanks))
  val newCoh     = Mux(s3Probe, probeNew, Mux(s3RefillReq, installCoh, MetaState.UD))

  // Wait for both writebacks before updating the arrays: victim first, then the new line's PassDirty or WriteBackFull.
  val wb1Fire = io.wbReq.fire && !sent(S3Channel.FirstWriteBack)
  val wb2Fire = io.wbReq.fire && sent(S3Channel.FirstWriteBack)
  io.wbReq.valid := s3Valid && ((doWb1 && !sent(S3Channel.FirstWriteBack)) || (doWb2 && sent(
    S3Channel.FirstWriteBack
  ) && !sent(S3Channel.SecondWriteBack)))
  val wbClear                           =
    (!doWb1 || sent(S3Channel.FirstWriteBack) || wb1Fire) && (!doWb2 || sent(S3Channel.SecondWriteBack) || wb2Fire)
  def armed(need: Bool, idx: Int): Bool = s3Valid && need && !sent(idx) && wbClear
  io.tagWrite.valid := armed(doTag, S3Channel.Tag)
  io.tagWrite.bits.idx := s3Hold.set
  io.tagWrite.bits.wayEn := UIntToOH(s3Way)
  // Tag SRAM ignores vaddr. Keep driving the low bits of the legacy WPU port.
  io.tagWrite.bits.vaddr := s3Hold.vaddr(VTagBits - 1, 0)
  io.tagWrite.bits.tag := getPhysicalTag(s3Hold.addr)

  io.metaWrite.valid         := armed(doMeta, S3Channel.Meta)
  io.metaWrite.bits.idx      := s3Hold.set
  io.metaWrite.bits.wayEn    := UIntToOH(s3Way)
  io.metaWrite.bits.meta.coh := newCoh

  io.dataWrite.valid         := armed(doData, S3Channel.Data)
  io.dataWrite.bits.addr     := idxAddr(s3Hold.addr, s3Hold.set)
  io.dataWrite.bits.wayEn    := UIntToOH(s3Way)
  io.dataWrite.bits.bankMask := writeBanks
  io.dataWrite.bits.data     := writeWords

  val sendSecond   = sent(S3Channel.FirstWriteBack) && doWb2
  val wbIsVictim   = victimWb && !sendSecond
  val wbIsProbe    = s3Probe
  val probeOpcode  = Mux(probeNeedWb, WbOpcode.SnpRespData, WbOpcode.SnpResp)
  val victimOpcode = Mux(s3ReplaceDirty, WbOpcode.WriteBackFull, WbOpcode.Evict)
  val lineOpcode   = Mux(keepShared, WbOpcode.PassDirty, WbOpcode.WriteBackFull)
  val wbOpcode     = Mux(wbIsProbe, probeOpcode, Mux(wbIsVictim, victimOpcode, lineOpcode))
  val wbPassDirty  = Mux(wbIsProbe, probeNeedWb && s3Coh === MetaState.UD, Mux(wbIsVictim, s3ReplaceDirty, true.B))
  val wbResp       = Mux(
    wbIsProbe,
    Mux(s3Hit, metaToChi(probeNew), WbChiResp.I),
    Mux(wbIsVictim, WbChiResp.I, Mux(keepShared, WbChiResp.SC_PD, WbChiResp.I)),
  )
  io.wbReq.bits.addr      := Mux(wbIsVictim, s3ReplaceAddr, lineAddr(s3Hold.addr))
  io.wbReq.bits.data      := Mux(
    wbIsProbe,
    Mux(probeNeedWb, wordsToLine(s3Word), 0.U),
    Mux(wbIsVictim, Mux(s3ReplaceDirty, wordsToLine(s3Word), 0.U), Mux(lineWb, refillLine, 0.U)),
  )
  io.wbReq.bits.opcode    := wbOpcode
  io.wbReq.bits.resp      := wbResp
  io.wbReq.bits.passDirty := wbPassDirty
  io.wbReq.bits.respErr   := 0.U(chi.respErrBits.W)
  io.wbReq.bits.snpTxnId  := Mux(wbIsProbe, s3Hold.snpTxnId, 0.U)

  def channelDone(need: Bool, fire: Bool, idx: Int): Bool = !need || sent(idx) || fire
  // Respond after the arrays and writeback queue accept all writes. Each writeback needs a separate handshake.
  val writesDone                                          =
    channelDone(doTag, io.tagWrite.fire, S3Channel.Tag) &&
      channelDone(doMeta, io.metaWrite.fire, S3Channel.Meta) &&
      channelDone(doData, io.dataWrite.fire, S3Channel.Data) &&
      channelDone(doWb1, wb1Fire, S3Channel.FirstWriteBack) &&
      channelDone(doWb2, wb2Fire, S3Channel.SecondWriteBack)
  io.probeResp.valid := s3Valid && doProbeResp && !sent(S3Channel.ProbeResponse) && writesDone
  io.probeResp.bits.id := s3Hold.id
  io.probeResp.bits.hit := s3Hit
  io.probeResp.bits.coh := Mux(s3Hit, probeNew, MetaState.I)
  io.probeResp.bits.hasData := probeNeedWb
  io.probeResp.bits.passDirty := s3Hit && s3Coh === MetaState.UD

  s3Respond := s3Valid && (doAtomicResp || doS3Replay) && !sent(S3Channel.AtomicResponse) && writesDone
  val replayResp = s2Replay || (s3Respond && doS3Replay)
  val oldData    = Cat(Mux(twoBanks3, old1, 0.U), old0)
  respQ.io.enq.valid            := s3Respond || s2Replay
  respQ.io.enq.bits.replay      := replayResp
  respQ.io.enq.bits.data        := Mux(replayResp, 0.U, Mux(s3SC, (!scOk).asUInt, oldData))
  respQ.io.enq.bits.lr_sc_valid := !replayResp && s3ResvValid

  io.storeHit.valid       := s3Valid && s3Store && !sent(S3Channel.StoreHit) && writesDone
  io.storeHit.bits.miss   := false.B
  io.storeHit.bits.replay := false.B
  io.storeHit.bits.id     := s3Hold.id

  s3Done  := s3Valid &&
    channelDone(doTag, io.tagWrite.fire, S3Channel.Tag) &&
    channelDone(doMeta, io.metaWrite.fire, S3Channel.Meta) &&
    channelDone(doData, io.dataWrite.fire, S3Channel.Data) &&
    channelDone(doWb1, wb1Fire, S3Channel.FirstWriteBack) &&
    channelDone(doWb2, wb2Fire, S3Channel.SecondWriteBack) &&
    channelDone(doProbeResp, io.probeResp.fire, S3Channel.ProbeResponse) &&
    channelDone(doAtomicResp || doS3Replay, s3RespFire, S3Channel.AtomicResponse) &&
    channelDone(s3Store, io.storeHit.fire, S3Channel.StoreHit)
  s3Ready := !s3Valid || s3Done

  io.mainPipeInfo.s3Done       := s3Done && s3RefillReq
  io.mainPipeInfo.s3MissId     := s3Hold.missId
  io.mainPipeInfo.installed    := s3Done && doInstall
  io.mainPipeInfo.finalCoh     := Mux(refillErr || pendInv, MetaState.I, Mux(doInstall, installCoh, refillCoh))
  io.mainPipeInfo.suggestValid := s3Done && s3Suggest
  io.mainPipeInfo.suggestWay   := s3SuggestWay

  // Only SnpMakeInvalid notifies MissQueue. ToInvalid, ToShared and ToClean do not block installation:
  // before data arrives the old array answers the snoop; afterward ProbeQueue holds it.
  // Keep takeBuffer low. Asserting it would clear snoopDone, but MainPipe has no port to consume the buffer.
  val snpDrop = s3Hold.probeOp === CompactCHIOpcode.Snp.SnpMakeInvalid
  io.snoopNotice.valid           := s3Done && s3Probe && snpDrop
  io.snoopNotice.bits.addr       := lineAddr(s3Hold.addr)
  io.snoopNotice.bits.alias      := getTagAlias(s3Hold.vaddr)
  io.snoopNotice.bits.finalCoh   := MetaState.I
  io.snoopNotice.bits.takeBuffer := false.B
  io.snoopNotice.bits.drop       := true.B
  io.busy                        := s1Valid || s2Valid || s3Valid || respQ.io.deq.valid

  val probeClears = s3Done && s3Probe && lineMatch && lrscCount =/= 0.U
  val scClears    = s3Done && s3SC
  val lrSets      = s3Done && cmdIsLr && (s3LR || refillOp)
  val clearing    = scClears || probeClears || (io.invalidResvSet && !lrSets)

  when(scClears || probeClears || (io.invalidResvSet && !lrSets)) {
    lrscCount := 0.U
  }.elsewhen(lrSets) {
    lrscCount := LRSC.InitialCount.U
    lrscAddr  := lineAddr(s3Hold.addr)
  }.elsewhen(lrscCount =/= 0.U) {
    lrscCount := lrscCount - 1.U
  }

  io.lrscBlockedBlock.valid := resvValid && !clearing
  io.lrscBlockedBlock.bits  := lrscAddr
  io.updateResvSet          := lrSets
  io.blockLR                := (lrscCount =/= 0.U && !clearing) || lrSets

  for (i <- io.replaceAccess.indices) {
    plru.io.access(i) := io.replaceAccess(i)
  }
  val plruTouch = s3Done && (doStoreData || doAtomicData || doInstall)
  plru.io.access(MainPipePort).valid    := plruTouch
  plru.io.access(MainPipePort).bits.set := s3Hold.set
  plru.io.access(MainPipePort).bits.way := s3Way

  when(s0Fire)(s1Valid := true.B)
    .elsewhen(s1Fire)(s1Valid := false.B)
  when(s1Fire)(s2Valid := true.B)
    .elsewhen(s2Done)(s2Valid := false.B)
  when(s2Fire)(s3Valid := true.B)
    .elsewhen(s3Done)(s3Valid := false.B)

  assert(
    PopCount(Seq(io.probe.fire, io.refill.fire, io.store.fire, io.atomic.fire)) <= 1.U,
    "mainpipe accepts one request per cycle",
  )
  assert(!s1Valid || !s1First || PopCount(hitOh) <= 1.U, "tag should match at most one way")
  assert(!s1Valid || !twoBanks1 || s1Hold.wordIdx =/= (NumBanks - 1).U, "atomic pair must not cross a cache line")
  assert(!s1Valid || !isAMOCASQ(s1Hold.cmd) || !s1Hold.wordIdx(0), "AMOCAS.Q wordIdx must be even")
  assert(!s2Valid || !s2NeedData || s2Got || io.dataResp.valid, "data read must return on the first s2 cycle")
  assert(!io.tagWrite.valid || PopCount(io.tagWrite.bits.wayEn) === 1.U, "tag write selects one way")
  assert(!s3Valid || !s3RefillReq || s3CanInstall || !doInstall, "refill must not install without a legal way")
  assert(!s3Valid || !sharedStore, "store data cannot be merged into a shared refill")
  assert(!s2Replay || !io.missResp.handled, "s2 atomic replay must not accept the miss")
  assert(!doAtomicResp || !doS3Replay, "atomic completion and atomic replay are mutually exclusive")
  assert(!s3Valid || !refillErr || !doInstall, "a refill error must not install")
  assert(
    !io.wbReq.valid || io.wbReq.bits.opcode =/= WbOpcode.Evict || !io.wbReq.bits.passDirty,
    "Evict does not carry dirty data",
  )
  assert(
    !io.replaceQuery.valid || io.replaceQuery.bits(BlockOffsetBits - 1, 0) === 0.U,
    "victim query must be line aligned",
  )
  assert(
    !s3Valid || s3Hold.probeOp =/= CompactCHIOpcode.Snp.SnpMakeInvalid || !probeNeedWb,
    "SnpMakeInvalid does not return data",
  )
  assert(!io.wbReq.valid || wbOpcode =/= WbOpcode.SnpResp || !wbPassDirty, "SnpResp does not carry dirty data")
  assert(!io.wbReq.valid || wbOpcode =/= WbOpcode.PassDirty || wbPassDirty, "PassDirty writeback must set passDirty")
  assert(
    !io.wbReq.valid || !s3Probe || s3Hold.snpTxnId === io.wbReq.bits.snpTxnId,
    "snoop writeback must keep the original txnId",
  )
  assert(
    !(io.storeHit.valid && io.storeReplay.valid &&
      io.storeHit.bits.id === io.storeReplay.bits.id),
    "one store cannot hit and replay together",
  )
}
