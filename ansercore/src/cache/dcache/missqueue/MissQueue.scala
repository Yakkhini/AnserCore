// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.missqueue

import chisel3._
import chisel3.util._
import anserl2.compactchi._

import ansercore.Parameters
import ansercore.cache.dcache.{DCacheModule, MemoryOpConstants, MetaState}
import ansercore.cache.dcache.mainpipe.{MainPipeRefillInfo, MainPipeReq}

class MissQueue(implicit p: Parameters) extends DCacheModule with MemoryOpConstants {
  val io = IO(new MissQueueIO)

  val nCli    = MissQueueConst.nClients
  val entries = RegInit(0.U.asTypeOf(Vec(NumMissEntries, new MissEntry)))

  def setOf(addr: UInt, alias: UInt): UInt = dcacheSet(alias, addr)

  def overlay(base: UInt, neu: UInt, mask: UInt, nbytes: Int): UInt = {
    val bytes = Wire(Vec(nbytes, UInt(8.W)))
    for (b <- 0 until nbytes) {
      bytes(b) := Mux(mask(b), neu(8 * b + 7, 8 * b), base(8 * b + 7, 8 * b))
    }
    bytes.asUInt
  }

  def replaceHalf(line: UInt, high: Bool, half: UInt): UInt = {
    val low      = line(chi.dataBits - 1, 0)
    val highBits = line(BlockBits - 1, chi.dataBits)
    Mux(high, Cat(half, low), Cat(highBits, half))
  }

  def hasLoad(e: MissEntry): Bool =
    e.clients.map(c => c.valid && c.source === LOAD_SOURCE.U).reduce(_ || _)

  def reqFlit(txn: UInt, opcode: UInt, addr: UInt, alias: UInt, expData: Bool, expStash: Bool): CompactCHIReqFlit = {
    val f = Wire(new CompactCHIReqFlit(chi, chiWayBits))
    f              := 0.U.asTypeOf(new CompactCHIReqFlit(chi, chiWayBits))
    f.txnID        := txn
    f.srcID        := dcacheParams.dcacheNodeId.U
    f.tgtID        := dcacheParams.l2NodeId.U
    f.opcode       := opcode
    f.size         := BlockOffsetBits.U
    f.addr         := addr
    f.tagAlias     := alias
    f.expCompData  := expData
    f.expCompStash := expStash
    f
  }

  // Include snoops arriving this cycle. Registered state alone would reach S2 one cycle too late for refillInfo.
  def snoopNow(e: MissEntry): Bool =
    io.snoop.valid && e.busy && !e.refillDone &&
      lineAddr(e.addr) === lineAddr(io.snoop.bits.addr) && e.alias === io.snoop.bits.alias

  def refillView(e: MissEntry): MainPipeRefillInfo = {
    val view      = Wire(new MainPipeRefillInfo)
    val rawUnique = e.resp(1, 0) === 2.U
    val hitNow    = snoopNow(e)
    val finalNow  = Mux(hitNow, io.snoop.bits.finalCoh, e.snoopFinal)
    val forceSc   = (e.pendingSnoop || hitNow) && finalNow === MetaState.SC
    val suppress  = forceSc && e.storeMask.orR
    view.retUnique := rawUnique && !forceSc
    view.passDirty := Mux(suppress, true.B, e.resp(2))
    view.storeMask := Mux(suppress, 0.U, e.storeMask)
    view.storeData := e.storeData
    view.data      := Mux(suppress, overlay(e.data, e.storeData, e.storeMask, BlockBytes), e.data)
    view.error     := e.error
    view
  }

  def pipeReq(e: MissEntry, id: UInt): MainPipeReq = {
    val req = Wire(new MainPipeReq)
    req.cmd        := e.cmd
    req.vaddr      := e.vaddr
    req.addr       := e.addr
    req.tagAlias   := e.alias
    req.id         := e.clients(0).id
    req.missId     := id
    req.pc         := e.pc
    req.wordIdx    := e.wordIdx
    req.amoData    := e.amoData
    req.amoMask    := e.amoMask
    req.amoCmp     := e.amoCmp
    req.probeOp    := 0.U
    req.needData   := false.B
    req.snpTxnId   := 0.U
    req.replaceWay := Mux(e.isUpgrade, e.way, 0.U)
    req
  }

  val req           = io.missReq.bits
  val reqLine       = lineAddr(req.addr)
  val reqAlias      = getTagAlias(req.vaddr)
  val isPrefetchReq = req.source === SOFT_PREFETCH.U || req.source === DCACHE_PREFETCH_SOURCE.U
  val isPfr         = isPrefetchReq && req.cmd === M_PFR
  val isPfw         = isPrefetchReq && req.cmd === M_PFW

  val matchVec     = VecInit(entries.map { e =>
    e.busy && lineAddr(e.addr) === reqLine && e.alias === reqAlias
  })
  val matched      = matchVec.asUInt.orR
  val matchId      = PriorityEncoder(matchVec.asUInt)
  val freeVec      = VecInit(entries.map(!_.busy))
  val hasFree      = freeVec.asUInt.orR
  val allocId      = PriorityEncoder(freeVec.asUInt)
  val matchedEntry = entries(matchId)

  val txWant       = VecInit(entries.map(e => e.busy && !e.txreqDone))
  val txValid      = txWant.asUInt.orR
  val txId         = PriorityEncoder(txWant.asUInt)
  val opcodeFrozen = txValid && txId === matchId

  // Each entry tracks one outstanding refill with refillInflight. Other entries in MainPipe do not block issue.
  // Pick the lowest eligible index each cycle. MainPipe rejects same-set conflicts.
  val eligible      = VecInit(entries.map { e =>
    e.busy && e.dataDone && !e.refillDone && !e.refillInflight && !e.waitVictim
  })
  val refillValid   = eligible.asUInt.orR
  val refillId      = PriorityEncoder(eligible.asUInt)
  val sendingRefill = refillValid && refillId === matchId
  val mergeWindow   = matched && !matchedEntry.refillSent && !matchedEntry.refillInflight &&
    !matchedEntry.refillDone && !matchedEntry.waitVictim && !sendingRefill
  val hasSlot       = matchedEntry.clients.map(!_.valid).reduce(_ || _)
  val mergeSlot     = PriorityEncoder(VecInit(matchedEntry.clients.map(!_.valid)).asUInt)
  val isRs          = matchedEntry.opcode === CompactCHIOpcode.Req.ReadShared
  val isRu          = matchedEntry.opcode === CompactCHIOpcode.Req.ReadUnique
  val isMu          = matchedEntry.opcode === CompactCHIOpcode.Req.MakeUnique
  val canUpgrade    = isRs && !matchedEntry.txreqDone && !opcodeFrozen
  val allowLoad     = (req.isFromLoad || isPfr) && mergeWindow && hasSlot
  val allowStore    = req.isFromStore && mergeWindow && hasSlot && ((isRu || isMu) || canUpgrade)
  val allowPfw      = isPfw && mergeWindow && hasSlot && ((isRu || isMu) || canUpgrade)
  val allowMerge    = io.missReq.valid && matched && !io.wbBlock && !req.cancel &&
    (allowLoad || allowStore || allowPfw)
  val allowAlloc    = io.missReq.valid && !matched && hasFree && !io.wbBlock && !req.cancel

  io.missReq.ready     := true.B
  io.missResp.handled  := allowMerge || allowAlloc
  io.missResp.merged   := allowMerge
  io.missResp.id       := Mux(allowMerge, matchId, allocId)
  io.missResp.sameAddr := io.missReq.valid && matched && !allowMerge

  val allocOp = Mux(
    req.isFromStore && req.fullOverwrite,
    CompactCHIOpcode.Req.MakeUnique,
    Mux(
      req.isFromStore || req.isFromAMO || isPfw || req.scToUnique,
      CompactCHIOpcode.Req.ReadUnique,
      CompactCHIOpcode.Req.ReadShared,
    ),
  )

  val dat      = io.rxDat.bits
  val rsp      = io.rxRsp.bits
  val datIn    = io.rxDat.fire && dat.txnID < NumMissEntries.U
  val datIdx   = dat.txnID(MissIdBits - 1, 0)
  val rspIn    = io.rxRsp.fire && rsp.txnID < NumMissEntries.U
  val rspIdx   = rsp.txnID(MissIdBits - 1, 0)
  val rspDone  = rsp.opcode === CompactCHIOpcode.Rsp.Comp ||
    rsp.opcode === CompactCHIOpcode.Rsp.DBIDResp ||
    rsp.opcode === CompactCHIOpcode.Rsp.CompDBIDResp
  val rspStash = rsp.opcode === CompactCHIOpcode.Rsp.CompStash

  io.rxDat.ready := true.B

  val storeHits = Wire(Vec(NumMissEntries * nCli, Bool()))
  for (i <- 0 until NumMissEntries) {
    for (j <- 0 until nCli) {
      val client = entries(i).clients(j)
      storeHits(i * nCli + j) := entries(i).busy && entries(i).refillDone &&
        client.valid && client.source === STORE_SOURCE.U && !client.sent
    }
  }
  val storeAny  = storeHits.asUInt.orR
  val storeSel  = PriorityEncoder(storeHits.asUInt)
  val storeEnt  = storeSel(log2Up(nCli) + MissIdBits - 1, log2Up(nCli))
  val storeSlot = storeSel(log2Up(nCli) - 1, 0)
  val storeFail = !entries(storeEnt).installed
  io.storeDone.valid         := storeAny && !storeFail
  io.storeReplay.valid       := storeAny && storeFail
  io.storeDone.bits.miss     := false.B
  io.storeDone.bits.replay   := false.B
  io.storeDone.bits.id       := entries(storeEnt).clients(storeSlot).id
  io.storeReplay.bits.miss   := true.B
  io.storeReplay.bits.replay := true.B
  io.storeReplay.bits.id     := entries(storeEnt).clients(storeSlot).id
  val storeGo = io.storeDone.fire || io.storeReplay.fire

  val wakeVec = VecInit(entries.map(e => e.busy && e.refillDone && e.installed && !e.wakeSent && hasLoad(e)))
  val wakeAny = wakeVec.asUInt.orR
  val wakeId  = PriorityEncoder(wakeVec.asUInt)
  io.refillWakeup.valid        := wakeAny
  io.refillWakeup.bits.mshr_id := wakeId

  val replayVec = VecInit(entries.map(e => e.busy && e.refillDone && !e.installed && !e.replaySent && hasLoad(e)))
  val replayAny = replayVec.asUInt.orR
  val replayId  = PriorityEncoder(replayVec.asUInt)
  io.loadReplay.valid        := replayAny
  io.loadReplay.bits.mshr_id := replayId

  val ackWant  = VecInit(entries.map(e => e.busy && e.dataDone && e.dbidValid && !e.compackDone))
  val ackValid = ackWant.asUInt.orR
  val ackId    = PriorityEncoder(ackWant.asUInt)

  val beatOut = Wire(Vec(NumMissEntries, UInt(chi.dataBits.W)))

  for (i <- 0 until NumMissEntries) {
    val e            = entries(i)
    val mine         = i.U(MissIdBits.W)
    val doAlloc      = allowAlloc && allocId === mine
    val doMerge      = allowMerge && matchId === mine
    val rxd          = datIn && datIdx === mine && e.busy && e.opcode =/= CompactCHIOpcode.Req.MakeUnique && !e.dataDone
    val rxr          = rspIn && rspIdx === mine && e.busy && rspDone
    val rxStash      = rspIn && rspIdx === mine && e.busy && rspStash
    val doRefillFire = io.refill.fire && refillValid && refillId === mine
    val doS3         = io.mainPipeInfo.s3Done && e.refillInflight && io.mainPipeInfo.s3MissId === mine
    val snoopHit     = io.snoop.valid && e.busy && !e.refillDone && !doS3 &&
      lineAddr(e.addr) === lineAddr(io.snoop.bits.addr) && e.alias === io.snoop.bits.alias
    val dropHit      = io.probeDrop
      .map { d =>
        d.valid && e.busy && !e.refillDone &&
        lineAddr(e.addr) === lineAddr(d.bits.addr) && e.alias === d.bits.alias
      }
      .reduce(_ || _)
    val beatBit      = UIntToOH(dat.dataID, BeatsPerLine)
    val dupBeat      = (e.beatValid & beatBit).orR
    val halfHigh     = dat.dataID === 1.U
    val oldHalf      = Mux(halfHigh, e.data(BlockBits - 1, chi.dataBits), e.data(chi.dataBits - 1, 0))
    val storeHalf    = Mux(halfHigh, e.storeData(BlockBits - 1, chi.dataBits), e.storeData(chi.dataBits - 1, 0))
    val maskHalf     = Mux(halfHigh, e.storeMask(BlockBytes - 1, chi.dataBytes), e.storeMask(chi.dataBytes - 1, 0))
    val mergedBeat   = overlay(dat.data, storeHalf, maskHalf, chi.dataBytes)
    val writtenHalf  = Mux(dupBeat, oldHalf, mergedBeat)
    beatOut(i) := writtenHalf

    val step0    = Mux(
      doAlloc,
      Mux(
        allocOp === CompactCHIOpcode.Req.MakeUnique,
        req.storeData,
        overlay(0.U(BlockBits.W), req.storeData, req.storeMask, BlockBytes),
      ),
      e.data,
    )
    val step1    = Mux(rxd && !dupBeat, replaceHalf(step0, halfHigh, mergedBeat), step0)
    val dataNext = Mux(doMerge && req.isFromStore, overlay(step1, req.storeData, req.storeMask, BlockBytes), step1)

    val snoopDoneNext = Wire(Bool())
    snoopDoneNext                                            := e.snoopDone
    when(doAlloc)(snoopDoneNext                                            := true.B)
    when(io.bufferTake.valid && io.bufferTake.bits === mine)(snoopDoneNext := true.B)
    when(snoopHit && io.snoop.bits.takeBuffer)(snoopDoneNext               := false.B)

    val storeLeft   = e.clients.map(c => c.valid && c.source === STORE_SOURCE.U && !c.sent).reduce(_ || _)
    val loadPending = hasLoad(e) && Mux(e.installed, !e.wakeSent, e.refillDone && !e.replaySent)
    val canFree     = e.busy && e.dataDone && e.refillDone && e.compackDone && snoopDoneNext &&
      !storeLeft && !loadPending && !e.refillInflight && !doS3

    val busyNext = Wire(Bool())
    busyNext := e.busy
    when(canFree)(busyNext := false.B)
    when(doAlloc)(busyNext := true.B)

    val errorNext = Wire(Bool())
    errorNext                                             := e.error
    when(doAlloc)(errorNext                                             := false.B)
    when(rxd && dupBeat)(errorNext                                      := true.B)
    when(rxd && dat.opcode =/= CompactCHIOpcode.Dat.CompData)(errorNext := true.B)
    when(datIn && datIdx === mine && e.busy && e.opcode === CompactCHIOpcode.Req.MakeUnique) {
      errorNext := true.B
    }
    when(datIn && datIdx === mine && e.busy && e.dataDone)(errorNext    := true.B)

    val dbidNext      = Wire(UInt(chi.dbidBits.W))
    val respNext      = Wire(UInt(chi.respBits.W))
    val respErrNext   = Wire(UInt(chi.respErrBits.W))
    val dbidValidNext = Wire(Bool())
    val traceNext     = Wire(Bool())
    val compNext      = Wire(UInt(chi.downstreamNodeIdBits.W))
    dbidNext      := e.dbid
    respNext      := e.resp
    respErrNext   := e.respErr
    dbidValidNext := e.dbidValid
    traceNext     := e.traceTag
    compNext      := e.compId
    when(doAlloc)(dbidValidNext := false.B)

    when(rxr) {
      when(!e.dbidValid) {
        dbidNext      := rsp.dbID
        respNext      := rsp.resp
        respErrNext   := rsp.respErr
        traceNext     := rsp.traceTag
        compNext      := rsp.srcID
        dbidValidNext := true.B
        when(rsp.respErr =/= 0.U)(errorNext := true.B)
      }.otherwise {
        when(e.dbid =/= rsp.dbID || e.resp =/= rsp.resp || e.respErr =/= rsp.respErr) {
          errorNext := true.B
        }
      }
    }
    when(rxd) {
      val seen     = e.dbidValid || rxr
      val seenDbid = Mux(e.dbidValid, e.dbid, rsp.dbID)
      val seenResp = Mux(e.dbidValid, e.resp, rsp.resp)
      val seenErr  = Mux(e.dbidValid, e.respErr, rsp.respErr)
      when(!seen) {
        dbidNext      := dat.dbID
        respNext      := dat.resp
        respErrNext   := dat.respErr
        traceNext     := dat.traceTag
        compNext      := dat.srcID
        dbidValidNext := true.B
        when(dat.respErr =/= 0.U)(errorNext := true.B)
      }.otherwise {
        when(seenDbid =/= dat.dbID || seenResp =/= dat.resp || seenErr =/= dat.respErr) {
          errorNext := true.B
        }
      }
    }

    val dataDoneNext = Wire(Bool())
    dataDoneNext := e.dataDone
    val beatAfter                                             = Mux(rxd && !dupBeat, e.beatValid | beatBit, e.beatValid)
    when(doAlloc)(dataDoneNext                                             := false.B)
    when(rxd && beatAfter.andR)(dataDoneNext                               := true.B)
    when(rxr && e.opcode === CompactCHIOpcode.Req.MakeUnique)(dataDoneNext := true.B)

    val beatNext = Wire(UInt(BeatsPerLine.W))
    beatNext         := e.beatValid
    when(doAlloc)(beatNext         := 0.U)
    when(rxd && !dupBeat)(beatNext := e.beatValid | beatBit)

    val opNext = Wire(UInt(chi.reqOpcodeBits.W))
    opNext := e.opcode
    when(doAlloc)(opNext := allocOp)
    when(doMerge && (req.isFromStore || isPfw) && e.opcode === CompactCHIOpcode.Req.ReadShared) {
      opNext := CompactCHIOpcode.Req.ReadUnique
    }

    val maskNext      = Wire(UInt(BlockBytes.W))
    val storeDataNext = Wire(UInt(BlockBits.W))
    maskNext      := e.storeMask
    storeDataNext := e.storeData
    when(doAlloc) {
      maskNext      := Mux(req.isFromStore, req.storeMask, 0.U)
      storeDataNext := Mux(req.isFromStore, req.storeData, 0.U)
    }
    when(doMerge && req.isFromStore) {
      maskNext      := e.storeMask | req.storeMask
      storeDataNext := overlay(e.storeData, req.storeData, req.storeMask, BlockBytes)
    }

    val txreqNext = Wire(Bool())
    txreqNext                                   := e.txreqDone
    when(doAlloc)(txreqNext                                   := false.B)
    when(io.txReq.fire && txValid && txId === mine)(txreqNext := true.B)

    val refillSentNext = Wire(Bool())
    val inflightNext   = Wire(Bool())
    val refillDoneNext = Wire(Bool())
    val installedNext  = Wire(Bool())
    refillSentNext := e.refillSent
    inflightNext   := e.refillInflight
    refillDoneNext := e.refillDone
    installedNext  := e.installed
    when(doAlloc) {
      refillSentNext := false.B
      inflightNext   := false.B
      refillDoneNext := false.B
      installedNext  := false.B
    }
    when(doRefillFire) {
      refillSentNext := true.B
      inflightNext   := true.B
    }
    val installOk = io.mainPipeInfo.installed || io.mainPipeInfo.finalCoh === MetaState.I
    when(doS3) {
      inflightNext  := false.B
      installedNext := io.mainPipeInfo.installed
      when(installOk)(refillDoneNext := true.B)
    }

    val compackNext = Wire(Bool())
    compackNext                                     := e.compackDone
    when(doAlloc)(compackNext                                     := false.B)
    when(io.txRsp.fire && ackValid && ackId === mine)(compackNext := true.B)

    val pendNext  = Wire(Bool())
    val finalNext = Wire(UInt(2.W))
    pendNext  := e.pendingSnoop
    finalNext := e.snoopFinal
    when(doAlloc) {
      pendNext  := false.B
      finalNext := MetaState.I
    }
    // Record only SnpMakeInvalid. Other snoops use the old array if data has not arrived yet.
    // Once data arrives, ProbeQueue holds those snoops until release without blocking installation.
    when((snoopHit && io.snoop.bits.drop) || dropHit) {
      pendNext  := true.B
      finalNext := MetaState.I
    }

    val waitNext = Wire(Bool())
    val cntNext  = Wire(UInt(log2Up(MissQueueConst.victimRetry).W))
    waitNext := e.waitVictim
    cntNext  := e.waitCnt
    when(doAlloc) {
      waitNext := false.B
      cntNext  := 0.U
    }
    when(doS3) {
      when(installOk) {
        waitNext := false.B
      }.otherwise {
        waitNext := true.B
        cntNext  := 0.U
      }
    }
    when(e.waitVictim && !doS3 && !doAlloc) {
      when(e.waitCnt === (MissQueueConst.victimRetry - 1).U) {
        waitNext := false.B
      }.otherwise {
        cntNext := e.waitCnt + 1.U
      }
    }

    val wakeNext   = Wire(Bool())
    val replayNext = Wire(Bool())
    wakeNext     := e.wakeSent
    replayNext   := e.replaySent
    when(doAlloc) {
      wakeNext   := false.B
      replayNext := false.B
    }
    when(io.refillWakeup.fire && wakeId === mine)(wakeNext   := true.B)
    when(io.loadReplay.fire && replayId === mine)(replayNext := true.B)

    val hintNext     = Wire(Bool())
    val hintHalfNext = Wire(Bool())
    hintNext     := e.hintValid
    hintHalfNext := e.hintHalf
    when(doAlloc)(hintNext := false.B)
    when(rxStash)(hintNext := true.B)
    when(io.l2Hint.valid && io.l2Hint.bits.id === mine) {
      hintNext     := true.B
      hintHalfNext := io.l2Hint.bits.half
    }

    e.busy           := busyNext
    e.data           := dataNext
    e.error          := errorNext
    e.dbid           := dbidNext
    e.resp           := respNext
    e.respErr        := respErrNext
    e.dbidValid      := dbidValidNext
    e.traceTag       := traceNext
    e.compId         := compNext
    e.dataDone       := dataDoneNext
    e.beatValid      := beatNext
    e.opcode         := opNext
    e.storeMask      := maskNext
    e.storeData      := storeDataNext
    e.txreqDone      := txreqNext
    e.refillSent     := refillSentNext
    e.refillInflight := inflightNext
    e.refillDone     := refillDoneNext
    e.installed      := installedNext
    e.compackDone    := compackNext
    e.snoopDone      := snoopDoneNext
    e.pendingSnoop   := pendNext
    e.snoopFinal     := finalNext
    e.waitVictim     := waitNext
    e.waitCnt        := cntNext
    e.wakeSent       := wakeNext
    e.replaySent     := replayNext
    e.hintValid      := hintNext
    e.hintHalf       := hintHalfNext

    when(doAlloc) {
      e.source    := req.source
      e.cmd       := req.cmd
      e.addr      := reqLine
      e.vaddr     := req.vaddr
      e.pc        := req.pc
      e.alias     := reqAlias
      e.isUpgrade := req.scToUnique
      e.way       := Mux(req.scToUnique, req.occupyWay, 0.U)
      e.stash     := isPrefetchReq
      e.amoData   := req.amoData
      e.amoMask   := req.amoMask
      e.amoCmp    := req.amoCmp
      e.wordIdx   := req.wordIdx
    }

    for (j <- 0 until nCli) {
      val c          = e.clients(j)
      val validNext  = Wire(Bool())
      val idNext     = Wire(UInt(ReqIdWidth.W))
      val sourceNext = Wire(UInt(SourceTypeWidth.W))
      val halfNext   = Wire(Bool())
      val sentNext   = Wire(Bool())
      validNext  := c.valid
      idNext     := c.id
      sourceNext := c.source
      halfNext   := c.half
      sentNext   := c.sent
      when(doAlloc) {
        validNext  := (j == 0).B
        idNext     := req.id
        sourceNext := req.source
        halfNext   := req.vaddr(DCacheToL2AddrOffsetWidth)
        sentNext   := false.B
      }
      when(doMerge && hasSlot && mergeSlot === j.U) {
        validNext  := true.B
        idNext     := req.id
        sourceNext := req.source
        halfNext   := req.vaddr(DCacheToL2AddrOffsetWidth)
        sentNext   := false.B
      }
      when(storeGo && storeEnt === mine && storeSlot === j.U)(sentNext := true.B)
      when(canFree)(validNext                                          := false.B)
      c.valid    := validNext
      c.id       := idNext
      c.source   := sourceNext
      c.half     := halfNext
      c.sent     := sentNext
    }
  }

// *********************************************L2 Channle********************************************* //

  val txEntry  = entries(txId)
  val missTxn  = Cat(0.U((chi.txnIdBits - MissIdBits).W), txId)
  val missFlit = reqFlit(
    missTxn,
    txEntry.opcode,
    txEntry.addr,
    txEntry.alias,
    txEntry.opcode === CompactCHIOpcode.Req.ReadShared ||
      txEntry.opcode === CompactCHIOpcode.Req.ReadUnique,
    txEntry.stash,
  )

  val sIdle :: sSendReq :: sWaitResp :: sLSQResp :: Nil = Enum(4)
  val cmoState                                          = RegInit(sIdle)
  val cmoOp                                             = Reg(UInt(chi.reqOpcodeBits.W))
  val cmoLine                                           = Reg(UInt(PAddrBits.W))
  val cmoErr                                            = RegInit(false.B)

  val cmoBlocked = entries.map(e => e.busy && lineAddr(e.addr) === cmoLine).reduce(_ || _)
  val cmoSend    = cmoState === sSendReq && !txValid && !cmoBlocked && !io.cmoWbBlock
  val cmoTxn     = cmoTxnIdInt.U(chi.txnIdBits.W)
  val cmoFlit    = reqFlit(cmoTxn, cmoOp, cmoLine, 0.U(chi.tagAliasBits.W), false.B, false.B)

  io.txReq.valid := txValid || cmoSend
  io.txReq.bits  := Mux(txValid, missFlit, cmoFlit)

  io.cmoReq.ready         := cmoState === sIdle
  io.cmoResp.valid        := cmoState === sLSQResp
  io.cmoResp.bits.address := cmoLine
  io.cmoResp.bits.error   := cmoErr
  io.cmoQuery.valid       := cmoState === sSendReq
  io.cmoQuery.bits        := cmoLine

  val cmoRsp = io.rxRsp.fire && rsp.txnID === cmoTxn && rsp.opcode === CompactCHIOpcode.Rsp.CompCMO
  // Reject IDs 17-34 here so MissQueue cannot consume WriteBackQueue completions.
  io.rxRsp.ready := rsp.txnID < NumMissEntries.U || (rsp.txnID === cmoTxn && cmoState === sWaitResp)

  switch(cmoState) {
    is(sIdle) {
      when(io.cmoReq.fire) {
        cmoState := sSendReq
        cmoOp    := io.cmoReq.bits.opcode
        cmoLine  := lineAddr(io.cmoReq.bits.address)
        cmoErr   := false.B
      }
    }
    is(sSendReq) {
      when(io.txReq.fire && !txValid)(cmoState := sWaitResp)
    }
    is(sWaitResp) {
      when(cmoRsp) {
        cmoState := sLSQResp
        cmoErr   := rsp.respErr =/= CompactCHIRespErr.NoError
      }
    }
    is(sLSQResp) {
      when(io.cmoResp.fire)(cmoState := sIdle)
    }
  }

  val ackEntry = entries(ackId)
  io.txRsp.valid         := ackValid
  io.txRsp.bits          := 0.U.asTypeOf(new CompactCHIUpRspFlit(chi))
  io.txRsp.bits.txnID    := ackEntry.dbid
  io.txRsp.bits.srcID    := dcacheParams.dcacheNodeId.U
  io.txRsp.bits.tgtID    := ackEntry.compId
  io.txRsp.bits.opcode   := CompactCHIOpcode.Rsp.CompAck
  io.txRsp.bits.traceTag := ackEntry.traceTag

  io.refill.valid := refillValid
  io.refill.bits  := pipeReq(entries(refillId), refillId)
  // Select the entry by the current S2 missId. Refills in S1 and S3 do not use this sideband.
  // Derive s2Refill from S2 registers, not refillInfo.valid, to avoid a combinational loop.
  val infoEntry = entries(io.mainPipeInfo.s2MissId)
  io.refillInfo.valid := io.mainPipeInfo.s2Refill && infoEntry.busy &&
    infoEntry.refillInflight && infoEntry.dataDone
  io.refillInfo.bits  := refillView(infoEntry)
  io.refillError      := io.refillInfo.valid && infoEntry.error

  // Check only recorded snoops here. refillView passes incoming snoops to the refill still in S2.
  // Including incoming snoops here would create a combinational loop through MainPipe's S3 completion logic.
  val pendingEntry = entries(io.pendingQuery.bits)
  val dropNow      = io.probeDrop
    .map { d =>
      d.valid && lineAddr(pendingEntry.addr) === lineAddr(d.bits.addr) &&
      pendingEntry.alias === d.bits.alias
    }
    .reduce(_ || _)
  // Check queued MakeInvalid requests in dropNow to prevent installation even if the refill has reached S3.
  io.pendingInvalidate := io.pendingQuery.valid && pendingEntry.busy &&
    (dropNow || (pendingEntry.pendingSnoop && pendingEntry.snoopFinal === MetaState.I))

  // Count distinct ways, not MSHRs. OR the one-hot masks before counting so a shared way counts only once.
  // With four ways, reject reservations once three are occupied to leave a victim for a later miss.
  // XiangShan uses miss_req_pipe_reg to cover the cycle between acceptance and allocation. Here doAlloc
  // records isUpgrade and way on the accepting edge, so both fields are already visible next cycle.
  for (pidx <- io.occupySet.indices) {
    val hit     = entries.map { e =>
      e.busy && e.isUpgrade && !e.refillDone &&
      setOf(e.addr, e.alias) === io.occupySet(pidx).bits
    }
    val ways    = entries.zip(hit).map { case (e, h) => Mux(h, e.way, 0.U) }
    val wayMask = ways.reduce(_ | _)
    io.occupyWay(pidx)  := wayMask
    io.occupyFail(pidx) := io.occupySet(pidx).valid && PopCount(wayMask) > (NumWays - 2).U
  }

  io.replaceBlock := io.replaceQuery.valid && entries
    .map { e =>
      e.busy && lineAddr(e.addr) === lineAddr(io.replaceQuery.bits)
    }
    .reduce(_ || _)

  val fwdIdx   = Mux(datIn, datIdx, 0.U)
  val fwdEntry = entries(fwdIdx)
  val fwdHalf  = dat.dataID === 1.U
  val fwdWant  = fwdEntry.clients
    .map { c =>
      c.valid && c.source === LOAD_SOURCE.U && c.half === fwdHalf
    }
    .reduce(_ || _)
  io.forwardChi.valid     := datIn && fwdEntry.busy &&
    fwdEntry.opcode =/= CompactCHIOpcode.Req.MakeUnique && !fwdEntry.dataDone && fwdWant &&
    !(fwdEntry.beatValid & UIntToOH(dat.dataID, BeatsPerLine)).orR
  io.forwardChi.bits.id   := fwdIdx
  io.forwardChi.bits.half := fwdHalf
  io.forwardChi.bits.data := beatOut(fwdIdx)

  val readEntry = entries(io.forwardMshr.id)
  val readHigh  = io.forwardMshr.half
  io.forwardMshr.data.valid := readEntry.busy && hasLoad(readEntry) &&
    Mux(readHigh, readEntry.beatValid(1), readEntry.beatValid(0))
  io.forwardMshr.data.bits  := Mux(
    readHigh,
    readEntry.data(BlockBits - 1, chi.dataBits),
    readEntry.data(chi.dataBits - 1, 0),
  )

  io.bufferData := entries(io.bufferTake.bits).data
  for (i <- 0 until NumMissEntries) {
    io.snoopHold(i).valid      := entries(i).busy && entries(i).dataDone
    io.snoopHold(i).bits.addr  := entries(i).addr
    io.snoopHold(i).bits.alias := entries(i).alias
  }
  io.l2HintSeen := entries.map(_.hintValid)
  io.entryValid := entries.map(_.busy)
  io.entryAddr  := entries.map(_.addr)
  io.entryAlias := entries.map(_.alias)
  io.entryError := entries.map(_.error)

  io.wfi.safe := !entries.map(_.busy).reduce(_ || _) && cmoState === sIdle

  assert(!io.missReq.valid || PopCount(matchVec.asUInt) <= 1.U, "one in-flight miss per physical line and alias")
  val refillSetClash = entries.indices
    .flatMap { i =>
      entries.indices.drop(i + 1).map { j =>
        entries(i).refillInflight && entries(j).refillInflight &&
        setOf(entries(i).addr, entries(i).alias) === setOf(entries(j).addr, entries(j).alias)
      }
    }
    .reduce(_ || _)
  assert(!refillSetClash, "two refills in MainPipe must not share a set")
  assert(!allowAlloc || !req.scToUnique || PopCount(req.occupyWay) === 1.U, "SC to Unique must name exactly one way")
  assert(
    !io.cmoReq.fire || io.cmoReq.bits.opcode === CMOOpcode.CLEAN ||
      io.cmoReq.bits.opcode === CMOOpcode.FLUSH || io.cmoReq.bits.opcode === CMOOpcode.INVAL,
    "CMO opcode must be CleanShared, CleanInvalid or MakeInvalid",
  )
  assert(!io.txReq.valid || txValid || cmoSend, "TXREQ valid must belong to a miss or a CMO")
}
