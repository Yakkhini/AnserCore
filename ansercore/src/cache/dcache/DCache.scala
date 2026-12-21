// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache

import chisel3._
import chisel3.util.{PopCount, RegEnable}
import ansercore.Parameters
import ansercore.cache.dcache.array.{
  AbstractBankedDataArray,
  BankedDataArray,
  DuplicatedTagArray,
  MetaArray,
  SramedDataArray,
}
import ansercore.cache.dcache.loadpipe.LoadPipe
import ansercore.cache.dcache.mainpipe.MainPipe
import ansercore.cache.dcache.missqueue.{MissArb, MissHint, MissQueue}
import ansercore.cache.dcache.probequeue.ProbeQueue
import ansercore.cache.dcache.writebackqueue.WriteBackQueue

class DCache(implicit p: Parameters) extends DCacheModule {
  require(VAddrBits > UntagBits, "virtual address must include a tag above the set index")
  require(PAddrBits > UntagBits, "physical address must cover the indexed line address")
  require(PageOffsetBits >= BlockOffsetBits, "page offset must cover the cache-line offset")
  require(BankWordBits == XLEN, "each bank must hold one scalar word")
  require(chi.dataBytes * 2 == BlockBytes, "the refill path requires two beats per line")

  val io = IO(new DCacheIO)

  val tagArray  = Module(new DuplicatedTagArray)
  val metaArray = Module(new MetaArray)

  val bankedDataArray: AbstractBankedDataArray =
    if (p.enWPU) Module(new SramedDataArray) else Module(new BankedDataArray)

  val loadPipes      = Seq.tabulate(LoadPipelineWidth)(i => Module(new LoadPipe(i)))
  val mainPipe       = Module(new MainPipe)
  val missQueue      = Module(new MissQueue)
  val missArb        = Module(new MissArb)
  val writeBackQueue = Module(new WriteBackQueue)
  val probeQueue     = Module(new ProbeQueue)

  // Each LoadPipe has a dedicated Tag and Meta read port.
  for (i <- 0 until LoadPipelineWidth) {
    val ld = loadPipes(i).io

    ld.lsu               <> io.load(i)
    tagArray.io.read(i)  <> ld.tagRead
    metaArray.io.read(i) <> ld.metaRead
    ld.tagResp           := tagArray.io.resp(i)
    ld.metaResp          := metaArray.io.resp(i)

    bankedDataArray.io.load(i) <> ld.bankedDataRead
    ld.bankedDataResp          := bankedDataArray.io.loadResp(i)
    ld.bankConflict            := bankedDataArray.io.bankConflict(i)
    ld.disableLoadFastWakeup   := bankedDataArray.io.disableLoadFastWakeup(i)

    ld.uniqueOccupyFail             := missQueue.io.occupyFail(i)
    missQueue.io.occupySet(i).valid := ld.uniqueOccupyValid
    missQueue.io.occupySet(i).bits  := ld.uniqueOccupySet
    writeBackQueue.io.blockQuery(i) := ld.wbqConflictCheck
    ld.wbqBlockMissReq              := writeBackQueue.io.block(i)
    mainPipe.io.replaceAccess(i)    := ld.replaceAccess
    ld.missResp                     := missQueue.io.missResp
  }

  val mp = mainPipe.io
  tagArray.io.read(MainPipePort)  <> mp.tagRead
  metaArray.io.read(MainPipePort) <> mp.metaRead
  mp.tagResp                      := tagArray.io.resp(MainPipePort)
  mp.metaResp                     := metaArray.io.resp(MainPipePort)
  tagArray.io.write               <> mp.tagWrite
  metaArray.io.write              <> mp.metaWrite
  bankedDataArray.io.line         <> mp.dataRead
  mp.dataResp                     := bankedDataArray.io.lineResp
  bankedDataArray.io.write        <> mp.dataWrite

  missArb.io.in(MainPipeMissPort) <> mp.missReq
  for (i <- loadPipes.indices) {
    missArb.io.in(LoadMissPortBase + i) <> loadPipes(i).io.missReq
  }
  missQueue.io.missReq            <> missArb.io.out
  // MainPipe owns arbiter port 0, so missResp belongs to it whenever its request fires.
  mp.missResp                     := missQueue.io.missResp
  // Both load ports already check for WriteBackQueue conflicts. Do not block them again here.
  missQueue.io.wbBlock            := false.B

  mp.refill                     <> missQueue.io.refill
  mp.refillInfo                 := missQueue.io.refillInfo
  missQueue.io.mainPipeInfo     := mp.mainPipeInfo
  missQueue.io.pendingQuery     := mp.pendingSnoop
  mp.pendingInvalidate          := missQueue.io.pendingInvalidate
  missQueue.io.snoop            := mp.snoopNotice
  missQueue.io.bufferTake.valid := false.B
  missQueue.io.bufferTake.bits  := 0.U
  missQueue.io.l2Hint.valid     := false.B
  missQueue.io.l2Hint.bits      := 0.U.asTypeOf(new MissHint)

  missQueue.io.occupySet(MainPipePort) := mp.occupySet
  mp.occupyWay                         := missQueue.io.occupyWay(MainPipePort)
  mp.occupyFail                        := missQueue.io.occupyFail(MainPipePort)
  missQueue.io.replaceQuery            := mp.replaceQuery
  mp.replaceBlock                      := missQueue.io.replaceBlock

  writeBackQueue.io.req                      <> mp.wbReq
  // Notify the LSU of the physical line address one cycle after the writeback queue accepts a request.
  io.release.valid                           := RegNext(writeBackQueue.io.req.fire, false.B)
  io.release.bits.paddr                      := RegEnable(writeBackQueue.io.req.bits.addr, writeBackQueue.io.req.fire)
  writeBackQueue.io.blockQuery(MainPipePort) := mp.wbQuery
  mp.wbBlock                                 := writeBackQueue.io.block(MainPipePort)
  writeBackQueue.io.blockQuery(CMOQueryPort) := missQueue.io.cmoQuery
  missQueue.io.cmoWbBlock                    := writeBackQueue.io.block(CMOQueryPort)

  probeQueue.io.pipeReq         <> mp.probe
  probeQueue.io.missHold        := missQueue.io.snoopHold
  missQueue.io.probeDrop        := probeQueue.io.dropLine
  probeQueue.io.probeResp       <> mp.probeResp
  probeQueue.io.lrscLockedBlock := mp.lrscBlockedBlock
  probeQueue.io.updateResvSet   := mp.updateResvSet
  // MainPipe clears the reservation when a matching probe reaches S3.
  mp.invalidResvSet             := false.B

  mp.store                    <> io.store.req
  io.store.main_pipe_hit_resp <> mp.storeHit
  io.store.refill_hit_resp    <> missQueue.io.storeDone
  val replay = io.store.replay_resp
  replay.valid                   := mp.storeReplay.valid || missQueue.io.storeReplay.valid
  replay.bits                    := Mux(mp.storeReplay.valid, mp.storeReplay.bits, missQueue.io.storeReplay.bits)
  mp.storeReplay.ready           := replay.ready
  missQueue.io.storeReplay.ready := replay.ready && !mp.storeReplay.valid

  mp.atomic           <> io.atomics.req
  io.atomics.resp     <> mp.atomicResp
  io.atomics.lr_block := mp.blockLR

  missQueue.io.cmoReq <> io.cmoReq
  io.cmoResp          <> missQueue.io.cmoResp
  io.forwardChi       := missQueue.io.forwardChi
  io.forwardMshr      <> missQueue.io.forwardMshr
  io.refillWakeup     <> missQueue.io.refillWakeup
  io.loadReplay       <> missQueue.io.loadReplay

  // Transaction IDs: 0-15 for MSHRs, 16 for CMO, 17-34 for WriteBackQueue. No credit flow control.
  io.l2.req   <> missQueue.io.txReq
  io.l2.evt   <> writeBackQueue.io.txEvt
  io.l2.txDat <> writeBackQueue.io.txDat
  io.l2.rxDat <> missQueue.io.rxDat
  io.l2.rxSnp <> probeQueue.io.rxSnp

  val rspId     = io.l2.rxRsp.bits.txnID
  val rspToMiss = rspId <= cmoTxnIdInt.U
  val rspToWb   = rspId >= wbTxnIdBaseInt.U && rspId < (wbTxnIdBaseInt + NumReleaseEntries).U
  missQueue.io.rxRsp.valid      := io.l2.rxRsp.valid && rspToMiss
  missQueue.io.rxRsp.bits       := io.l2.rxRsp.bits
  writeBackQueue.io.rxRsp.valid := io.l2.rxRsp.valid && rspToWb
  writeBackQueue.io.rxRsp.bits  := io.l2.rxRsp.bits
  io.l2.rxRsp.ready             := Mux(rspToWb, writeBackQueue.io.rxRsp.ready, Mux(rspToMiss, missQueue.io.rxRsp.ready, false.B))

  // Prioritize dataless snoop responses. CompAck can wait a cycle, but a stalled snoop can block L2.
  val snpRsp = writeBackQueue.io.txRsp
  val ackRsp = missQueue.io.txRsp
  io.l2.txRsp.valid := snpRsp.valid || ackRsp.valid
  io.l2.txRsp.bits  := Mux(snpRsp.valid, snpRsp.bits, ackRsp.bits)
  snpRsp.ready      := io.l2.txRsp.ready
  ackRsp.ready      := io.l2.txRsp.ready && !snpRsp.valid

  missQueue.io.wfi.req      := io.wfi.req
  writeBackQueue.io.wfi.req := io.wfi.req
  probeQueue.io.wfi.req     := io.wfi.req
  val loadBusy = loadPipes.map(_.io.busy).reduce(_ || _)
  io.wfi.safe := missQueue.io.wfi.safe && writeBackQueue.io.wfi.safe && probeQueue.io.wfi.safe && !mp.busy && !loadBusy

  /** ****************************************Assertion*************************************************** */
  // assert(!io.l2.rxRsp.valid || rspToMiss || rspToWb, "RXRSP txnId is not a miss, CMO, or writeback id")
  // assert(!io.l2.rxDat.fire || io.l2.rxDat.bits.txnID < NumMissEntries.U, "RXDAT txnId must be an MSHR")
  // assert(PopCount(Seq(snpRsp.fire, ackRsp.fire)) <= 1.U, "TXRSP sends one response per cycle")
}
