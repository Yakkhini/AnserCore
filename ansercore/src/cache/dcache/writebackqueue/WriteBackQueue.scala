// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.writebackqueue

import chisel3._
import chisel3.util._
import anserl2.compactchi._

import ansercore.Parameters
import ansercore.cache.dcache.DCacheModule

class WriteBackQueue(implicit p: Parameters) extends DCacheModule {
  val io = IO(new WriteBackQueueIO)

  require(wbTxnIdBaseInt == NumMissEntries + 1)
  require(wbTxnIdInt(NumReleaseEntries - 1) == NumMissEntries + NumReleaseEntries)
  require(chi.dataBits * 2 == BlockBits)

  val n       = NumReleaseEntries
  val entries = RegInit(VecInit(Seq.fill(n)(0.U.asTypeOf(new WriteBackEntry))))

  def isCopyBack(op: UInt): Bool =
    op === WbOpcode.WriteBackFull || op === WbOpcode.PassDirty

  def isEvt(op: UInt): Bool =
    op === WbOpcode.Evict || isCopyBack(op)

  def legalResp(resp: UInt): Bool =
    resp === WbChiResp.I || resp === WbChiResp.SC || resp === WbChiResp.UC ||
      resp === WbChiResp.I_PD || resp === WbChiResp.SC_PD || resp === WbChiResp.UC_PD

  val req      = io.req.bits
  val reqLine  = lineAddr(req.addr)
  val legalOp  =
    req.opcode === WbOpcode.Evict || req.opcode === WbOpcode.WriteBackFull ||
      req.opcode === WbOpcode.SnpResp || req.opcode === WbOpcode.SnpRespData ||
      req.opcode === WbOpcode.PassDirty
  val conflict = entries.map(e => e.busy && lineAddr(e.addr) === reqLine).reduce(_ || _)
  val freeOh   = VecInit(entries.map(!_.busy))
  val hasFree  = freeOh.asUInt.orR
  val allocId  = PriorityEncoder(freeOh.asUInt)
  io.req.ready := hasFree && !conflict && legalOp

  val reqResp = Mux(
    req.opcode === WbOpcode.PassDirty,
    WbChiResp.SC_PD,
    Mux(isEvt(req.opcode), WbChiResp.I, Mux(req.passDirty, req.resp | 4.U(chi.respBits.W), req.resp)),
  )

  val evtHold    = RegInit(false.B)
  val evtHoldIdx = RegInit(0.U(ReleaseIdBits.W))
  val rspHold    = RegInit(false.B)
  val rspHoldIdx = RegInit(0.U(ReleaseIdBits.W))
  val datHold    = RegInit(false.B)
  val datHoldIdx = RegInit(0.U(ReleaseIdBits.W))

  val evtWant  = VecInit(entries.map { e =>
    e.busy && e.dataReady && e.state === WbState.req && isEvt(e.opcode)
  })
  val rspWant  = VecInit(entries.map { e =>
    e.busy && e.dataReady && e.state === WbState.req && e.opcode === WbOpcode.SnpResp
  })
  val datStart = VecInit(entries.map { e =>
    e.busy && e.dataReady && e.state === WbState.dat && e.beatsLeft === BeatsPerLine.U && !e.dataSent
  })
  val datHeld  = datHold && entries(datHoldIdx).busy &&
    entries(datHoldIdx).state === WbState.dat && entries(datHoldIdx).beatsLeft =/= 0.U

  val evtIdx = Mux(evtHold, evtHoldIdx, PriorityEncoder(evtWant.asUInt))
  val rspIdx = Mux(rspHold, rspHoldIdx, PriorityEncoder(rspWant.asUInt))
  val datIdx = Mux(datHeld, datHoldIdx, PriorityEncoder(datStart.asUInt))
  io.txEvt.valid := evtHold || evtWant.asUInt.orR
  io.txRsp.valid := rspHold || rspWant.asUInt.orR
  io.txDat.valid := datHeld || (!datHold && datStart.asUInt.orR)

  val evtEntry = entries(evtIdx)
  io.txEvt.bits          := 0.U.asTypeOf(new CompactCHIEvtFlit(chi, chiWayBits))
  io.txEvt.bits.txnID    := wbTxnIdBaseInt.U + evtIdx
  io.txEvt.bits.srcID    := dcacheParams.dcacheNodeId.U
  io.txEvt.bits.tgtID    := dcacheParams.l2NodeId.U
  io.txEvt.bits.opcode   := Mux(
    evtEntry.opcode === WbOpcode.Evict,
    CompactCHIOpcode.Evt.Evict,
    CompactCHIOpcode.Evt.WriteBackFull,
  )
  io.txEvt.bits.addr     := evtEntry.addr
  io.txEvt.bits.traceTag := evtEntry.traceTag

  val rspEntry = entries(rspIdx)
  io.txRsp.bits          := 0.U.asTypeOf(new CompactCHIUpRspFlit(chi))
  io.txRsp.bits.txnID    := rspEntry.snpTxnId
  io.txRsp.bits.srcID    := dcacheParams.dcacheNodeId.U
  io.txRsp.bits.tgtID    := dcacheParams.l2NodeId.U
  io.txRsp.bits.opcode   := CompactCHIOpcode.Rsp.SnpResp
  io.txRsp.bits.respErr  := rspEntry.respErr
  io.txRsp.bits.resp     := rspEntry.resp
  io.txRsp.bits.traceTag := rspEntry.traceTag

  val datEntry  = entries(datIdx)
  val lowBeat   = datEntry.data(chi.dataBits - 1, 0)
  val highBeat  = datEntry.data(BlockBits - 1, chi.dataBits)
  val firstBeat = datEntry.beatsLeft === BeatsPerLine.U
  io.txDat.bits            := 0.U.asTypeOf(new CompactCHIUpDatFlit(chi))
  io.txDat.bits.txnID      := Mux(datEntry.opcode === WbOpcode.SnpRespData, datEntry.snpTxnId, datEntry.dbid)
  io.txDat.bits.srcID      := dcacheParams.dcacheNodeId.U
  io.txDat.bits.tgtID      := Mux(datEntry.rspSeen, datEntry.compSrc, dcacheParams.l2NodeId.U)
  io.txDat.bits.opcode     := Mux(
    datEntry.opcode === WbOpcode.SnpRespData,
    CompactCHIOpcode.Dat.SnpRespData,
    CompactCHIOpcode.Dat.CopyBackWrData,
  )
  io.txDat.bits.respErr    := datEntry.respErr
  io.txDat.bits.resp       := datEntry.resp
  io.txDat.bits.dataID     := Mux(firstBeat, 0.U, 1.U)
  io.txDat.bits.data       := Mux(firstBeat, lowBeat, highBeat)
  io.txDat.bits.byteEnable := Fill(chi.byteEnableBits, 1.U(1.W))
  io.txDat.bits.traceTag   := datEntry.traceTag

  when(io.txEvt.fire) {
    evtHold := false.B
  }.elsewhen(io.txEvt.valid) {
    evtHold    := true.B
    evtHoldIdx := evtIdx
  }
  when(io.txRsp.fire) {
    rspHold := false.B
  }.elsewhen(io.txRsp.valid) {
    rspHold    := true.B
    rspHoldIdx := rspIdx
  }
  when(io.txDat.fire && datEntry.beatsLeft === 1.U) {
    datHold := false.B
  }.elsewhen(io.txDat.valid) {
    datHold    := true.B
    datHoldIdx := datIdx
  }

  val rsp        = io.rxRsp.bits
  val rspBase    = wbTxnIdBaseInt.U(chi.txnIdBits.W)
  val rspLimit   = (wbTxnIdBaseInt + n).U(chi.txnIdBits.W)
  val rspInRange = rsp.txnID >= rspBase && rsp.txnID < rspLimit
  // Check the ID range before indexing the 18 entries. Subtracting the base from txnId 0 would underflow.
  val rspEnt     = Mux(rspInRange, rsp.txnID - rspBase, 0.U)(ReleaseIdBits - 1, 0)
  val rspWait    = Wire(Vec(n, Bool()))
  for (i <- 0 until n) {
    val e = entries(i)
    rspWait(i) := e.busy && isEvt(e.opcode) &&
      (e.state === WbState.waitComp || e.state === WbState.dat)
  }
  val rspExpect  = rspInRange && rspWait(rspEnt)
  io.rxRsp.ready := rspExpect

  for (i <- 0 until n) {
    val e        = entries(i)
    val mine     = i.U(ReleaseIdBits.W)
    val doAlloc  = io.req.fire && allocId === mine
    val rspHit   = io.rxRsp.fire && rspEnt === mine
    val evtFire  = io.txEvt.fire && evtIdx === mine
    val rspFire  = io.txRsp.fire && rspIdx === mine
    val datFire  = io.txDat.fire && datIdx === mine
    val copyBack = isCopyBack(e.opcode)
    val isComp   = rsp.opcode === CompactCHIOpcode.Rsp.Comp ||
      rsp.opcode === CompactCHIOpcode.Rsp.CompDBIDResp
    val isDbid   = rsp.opcode === CompactCHIOpcode.Rsp.DBIDResp ||
      rsp.opcode === CompactCHIOpcode.Rsp.CompDBIDResp

    val compNext      = Wire(Bool())
    val dbidValidNext = Wire(Bool())
    val dbidNext      = Wire(UInt(chi.dbidBits.W))
    val dataSentNext  = Wire(Bool())
    val rspSeenNext   = Wire(Bool())
    val compSrcNext   = Wire(UInt(chi.downstreamNodeIdBits.W))
    val traceNext     = Wire(Bool())
    val beatsNext     = Wire(UInt(BeatCountBits.W))
    val stateNext     = Wire(UInt(2.W))
    val busyNext      = Wire(Bool())

    compNext      := e.compGot
    dbidValidNext := e.dbidValid
    dbidNext      := e.dbid
    dataSentNext  := e.dataSent
    rspSeenNext   := e.rspSeen
    compSrcNext   := e.compSrc
    traceNext     := e.traceTag
    beatsNext     := e.beatsLeft
    stateNext     := e.state
    busyNext      := e.busy

    when(doAlloc) {
      compNext      := false.B
      dbidValidNext := false.B
      dbidNext      := 0.U
      dataSentNext  := false.B
      rspSeenNext   := false.B
      compSrcNext   := dcacheParams.l2NodeId.U
      traceNext     := false.B
      beatsNext     := Mux(req.opcode === WbOpcode.SnpRespData, BeatsPerLine.U, 0.U)
      stateNext     := Mux(req.opcode === WbOpcode.SnpRespData, WbState.dat, WbState.req)
    }
    when(rspHit && isComp)(compNext                   := true.B)
    when(rspHit && isDbid && !e.dbidValid) {
      dbidNext      := rsp.dbID
      dbidValidNext := true.B
    }
    when(rspHit && !e.rspSeen) {
      rspSeenNext := true.B
      compSrcNext := rsp.srcID
      traceNext   := rsp.traceTag
    }
    when(datFire && e.beatsLeft === 1.U)(dataSentNext := true.B)
    when(e.busy && datFire)(beatsNext                 := e.beatsLeft - 1.U)

    val entering = e.busy && copyBack && e.state === WbState.waitComp &&
      dbidValidNext && !e.dataSent && e.beatsLeft === 0.U
    when(entering) {
      stateNext := WbState.dat
      beatsNext := BeatsPerLine.U
    }
    when(evtFire)(stateNext := WbState.waitComp)
    when(e.busy && copyBack && e.state === WbState.dat && dataSentNext && !compNext) {
      stateNext := WbState.waitComp
    }

    val freeNow = e.busy && ((e.opcode === WbOpcode.Evict && e.state === WbState.waitComp && rspHit && isComp) ||
      (copyBack && dataSentNext && compNext) ||
      (e.opcode === WbOpcode.SnpResp && rspFire) ||
      (e.opcode === WbOpcode.SnpRespData && datFire && e.beatsLeft === 1.U))
    when(freeNow) {
      busyNext  := false.B
      stateNext := WbState.invalid
    }
    when(doAlloc)(busyNext := true.B)

    e.busy      := busyNext
    e.state     := stateNext
    e.compGot   := compNext
    e.dbidValid := dbidValidNext
    e.dbid      := dbidNext
    e.dataSent  := dataSentNext
    e.rspSeen   := rspSeenNext
    e.compSrc   := compSrcNext
    e.traceTag  := traceNext
    e.beatsLeft := beatsNext
    // dataReady becomes visible with busy. Allocation sees old register values, so data can issue only next cycle.
    e.dataReady := busyNext
    when(doAlloc) {
      e.opcode    := req.opcode
      e.resp      := reqResp
      e.respErr   := req.respErr
      e.passDirty := req.passDirty || req.opcode === WbOpcode.PassDirty
      e.snpTxnId  := req.snpTxnId
      e.addr      := reqLine
      e.data      := req.data
    }

    when(rspHit) {
      assert(
        rsp.opcode === CompactCHIOpcode.Rsp.Comp ||
          rsp.opcode === CompactCHIOpcode.Rsp.DBIDResp ||
          rsp.opcode === CompactCHIOpcode.Rsp.CompDBIDResp,
        "writeback RXRSP opcode is not a completion or a DBID",
      )
      assert(e.opcode =/= WbOpcode.Evict || isComp, "Evict waits for Comp or CompDBIDResp")
      assert(!isComp || !e.compGot, "writeback completion arrived twice")
      assert(!e.dbidValid || !isDbid || e.dbid === rsp.dbID, "writeback DBID changed")
    }
    assert(PopCount(Seq(evtFire, rspFire, datFire)) <= 1.U, "one writeback entry can use only one channel")
  }

  for (q <- io.blockQuery.indices) {
    val addr = lineAddr(io.blockQuery(q).bits)
    io.block(q) := io.blockQuery(q).valid &&
      entries.map(e => e.busy && lineAddr(e.addr) === addr).reduce(_ || _)
  }
  io.wfi.safe := !entries.map(_.busy).reduce(_ || _)

  assert(!io.req.valid || legalOp, "WriteEvictFull is off, opcode must be known")
  assert(!io.req.valid || req.addr(BlockOffsetBits - 1, 0) === 0.U, "writeback address must be line aligned")
  assert(!io.req.valid || req.opcode =/= WbOpcode.PassDirty || req.passDirty, "PassDirty request must set passDirty")
  assert(
    !io.req.valid || (req.opcode =/= WbOpcode.Evict && req.opcode =/= WbOpcode.SnpResp) || !req.passDirty,
    "Evict and SnpResp do not carry data",
  )
  assert(!io.req.fire || legalResp(reqResp), "writeback response state is not a CHI resp")
  assert(!io.rxRsp.valid || rspInRange, "RXRSP txnId is outside writeback ids 17 to 34")
  assert(!io.rxRsp.valid || rspExpect, "RXRSP writeback id is not waiting")
  assert(!io.txEvt.valid || evtWant(evtIdx), "TXEVT payload must stay on the selected entry")
  assert(!io.txRsp.valid || rspWant(rspIdx), "TXRSP payload must stay on the selected entry")
  assert(!io.txDat.valid || datEntry.state === WbState.dat, "TXDAT entry must be in s_dat")
  assert(
    !io.txDat.valid || datEntry.beatsLeft === 1.U || datEntry.beatsLeft === BeatsPerLine.U,
    "TXDAT beat counter must be 2 then 1",
  )
  assert(
    !io.txDat.valid || datEntry.opcode =/= WbOpcode.SnpRespData || !datEntry.dbidValid,
    "SnpRespData uses the snoop txnId, not a DBID",
  )
  assert(
    !io.txDat.valid || datEntry.opcode === WbOpcode.SnpRespData || datEntry.dbidValid,
    "CopyBackWrData cannot start before DBID",
  )
  for (i <- 0 until n) {
    for (j <- i + 1 until n) {
      assert(
        !entries(i).busy || !entries(j).busy || lineAddr(entries(i).addr) =/= lineAddr(entries(j).addr),
        "one address can occupy only one writeback entry",
      )
    }
  }
}
