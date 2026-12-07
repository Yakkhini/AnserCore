/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._

import anserl2.utils.{RoundRobinArbiter, StableArbiter}
import chisel3.{debug => _, _}
import chisel3.util._

/** Four-slice cache top with address routing and transaction-ID return routing. */
class L2Cache(
  c:              CompactCHIParams        = CompactCHIParams(tagAliasBits = 1),
  d:              ChiParams               = ChiParams(),
  p:              CacheParams             = CacheParams(),
  sliceCount:     Int                     = 4,
  prefetchConfig: prefetch.PrefetchConfig = prefetch.PrefetchConfig(),
) extends Module {
  require(sliceCount == 4, "the documented bank selector is PA[7:6]")
  require(p.lineOffsetBits == 6)
  require(p.aliasBits == c.tagAliasBits, "Compact CHI TagAlias_Width must match the cache alias width")
  require(prefetchConfig.localBopMshrReserve < p.mshrCount, "local BOP MSHR headroom must leave at least one entry")

  private val sliceBits            = log2Ceil(sliceCount)
  private val upstreamLocalBits    = math.max(p.wbbBits, p.mshrBits)
  private val downstreamLocalBits  = p.mshrBits
  private val mmioLocalBits        = p.mmioBits
  private val upstreamPrefixBits   = c.dbidBits - sliceBits - upstreamLocalBits
  private val downstreamPrefixBits = d.txnIdBits - 1 - sliceBits - downstreamLocalBits
  require(upstreamPrefixBits >= 1, "upstream DBID layout needs a namespace/prefix bit after Slice/local fields")
  require(
    c.dbidBits > mmioLocalBits && d.txnIdBits > mmioLocalBits,
    "MMIO entry ID must fit both upstream DBID and downstream TxnID",
  )
  require(downstreamPrefixBits >= 1, "downstream TxnID layout needs a namespace/prefix bit after Slice/local fields")

  private val virtualTraining = prefetchConfig.vbop.isDefined
  private val bopProfiles     = prefetchConfig.pbop.toSeq ++ prefetchConfig.vbop.toSeq

  val io = IO(new Bundle {
    val req                 = Flipped(Decoupled(new CompactCHIReqFlit(c, p.wayBits)))
    val vaddr               = Input(UInt(ProtocolWidths.vaddr.W))
    val vaddrValid          = Option.when(virtualTraining)(Input(Bool()))
    val prefetchTranslation = Option.when(virtualTraining)(new prefetch.PrefetchTranslation(p))
    val prefetchTask        = Flipped(Decoupled(new PrefetchReq(p)))
    val l1Prefetch          = Flipped(Valid(new prefetch.L1PrefetchReq))
    val evt                 = Flipped(Decoupled(new CompactCHIEvtFlit(c, p.wayBits)))

    val upRsp   = Decoupled(new CompactCHIDownRspFlit(c))
    val upDat   = Decoupled(new CompactCHIDownDatFlit(c))
    val upSnp   = Decoupled(new CompactCHISnpFlit(c))
    val upRspIn = Flipped(Decoupled(new CompactCHIUpRspFlit(c)))
    val upDatIn = Flipped(Decoupled(new CompactCHIUpDatFlit(c)))

    // Downstream compatibility views are fed from the same pre-link decoupled
    // streams; the active external boundary is `chi` below.
    val downReq   = Decoupled(new anserl2.chi.CHIREQ(d))
    val downRsp   = Flipped(Decoupled(new anserl2.chi.CHIRSP(d)))
    val downDat   = Flipped(Decoupled(new anserl2.chi.CHIDAT(d)))
    val downSnp   = Flipped(Decoupled(new anserl2.chi.CHISNP(d)))
    val downTxRsp = Decoupled(new anserl2.chi.CHIRSP(d))
    val downTxDat = Decoupled(new anserl2.chi.CHIDAT(d))
    val chi       = new anserl2.chi.PortIO(d)

    val l2NodeId                       = Input(UInt(d.nodeIdBits.W))
    val homeNodeId                     = Input(UInt(d.nodeIdBits.W))
    val flush                          = Input(Bool())
    val flushDone                      = Output(Bool())
    val resources                      = Output(new ResourceStatus(p, sliceCount))
    val replayStalls                   = Option.when(p.observeReplayStalls)(Output(Vec(sliceCount, new ReplayStalls(p))))
    val directorySet                   = Input(UInt(Widths.index(p.sets).W))
    val directoryWay                   = Input(UInt(p.wayBits.W))
    val directoryEntries               = Output(Vec(sliceCount, new DirectoryEntryObservation(p)))
    val directorySets                  = Output(UInt(32.W))
    val directoryWays                  = Output(UInt(32.W))
    val directorySlices                = Output(UInt(32.W))
    val directoryLineBytes             = Output(UInt(32.W))
    val directoryAddrBits              = Output(UInt(32.W))
    val dataStorageLines               = Output(Vec(sliceCount, UInt(p.lineBits.W)))
    val dataStorageErrors              = Output(Vec(sliceCount, Bool()))
    val prefetchTraining               = Output(Valid(new prefetch.PrefetchTrain(p)))
    val prefetchIssued                 = Output(Valid(new PrefetchReq(p)))
    val prefetchCompleted              = Output(Valid(new prefetch.PrefetchResponse(p)))
    val prefetchDropped                = Output(Valid(new PrefetchReq(p)))
    val l1PrefetchDropped              = Output(Valid(new prefetch.L1PrefetchReq))
    val l1PrefetchDroppedCount         = Output(UInt(32.W))
    val prefetchTrainingDropped        = Output(UInt(sliceCount.W))
    val prefetchDelayedTrainingDropped = Output(Bool())
    val prefetchBOPTrainingDropped     = Option.when(bopProfiles.size == 2)(Output(UInt(2.W)))
  })

  io.directorySets      := p.sets.U
  io.directoryWays      := p.ways.U
  io.directorySlices    := sliceCount.U
  io.directoryLineBytes := p.lineBytes.U
  io.directoryAddrBits  := p.addrBits.U

  val slices      = Seq.fill(sliceCount)(Module(new L2Slice(c, d, p, virtualTraining)))
  io.replayStalls.foreach(_ := VecInit(slices.map(_.io.replayStalls.get)))
  val mmio        = Module(new MMIOBridge(c, d, p))
  val trainArb    = Module(new StableArbiter(new prefetch.PrefetchTrain(p), sliceCount))
  val feedbackArb = Module(new StableArbiter(new prefetch.PrefetchResponse(p), sliceCount))
  for ((slice, i) <- slices.zipWithIndex) {
    trainArb.io.in(i)    <> slice.io.prefetchTrain
    feedbackArb.io.in(i) <> slice.io.prefetchResp
  }

  val bops              = bopProfiles.map { profile =>
    val bop = Module(new prefetch.PBestOffsetPrefetch(p, profile))
    bop.io.enable      := true.B
    bop.io.degree      := prefetchConfig.degree.U(2.W)
    bop.io.delayCycles := prefetchConfig.delayCycles.U
    bop.io.resp.valid  := feedbackArb.io.out.valid && feedbackArb.io.out.bits.prefetchSource ===
      (if (profile.virtualTrain) prefetch.PrefetchSource.VBOP else prefetch.PrefetchSource.PBOP).U
    bop.io.resp.bits   := feedbackArb.io.out.bits
    bop.io.translation.foreach(_ <> io.prefetchTranslation.get)
    bop
  }
  val queuedBOPTraining = if (bops.size == 2) {
    val fanout = Module(new prefetch.BOPTrainingFanout(p))
    fanout.io.in                                             <> trainArb.io.out
    for ((out, bop) <- fanout.io.out.zip(bops)) bop.io.train <> out
    io.prefetchBOPTrainingDropped.get                        := fanout.io.dropped
    fanout.io.queued
  } else {
    bops.headOption match {
      case Some(bop) => bop.io.train          <> trainArb.io.out
      case None      => trainArb.io.out.ready := true.B
    }
    0.U
  }
  feedbackArb.io.out.ready := true.B

  val pftOut     = Wire(Decoupled(new PrefetchReq(p)))
  val l1Receiver = Module(new prefetch.PrefetchReceiver(p))
  l1Receiver.io.enable      := true.B
  l1Receiver.io.in.valid    := io.l1Prefetch.valid
  l1Receiver.io.in.bits     := io.l1Prefetch.bits
  io.l1PrefetchDropped      := l1Receiver.io.dropped
  io.l1PrefetchDroppedCount := l1Receiver.io.droppedCount
  val pftArb = Module(new StableArbiter(new PrefetchReq(p), 2 + bops.size))
  pftArb.io.in(0) <> io.prefetchTask
  pftArb.io.in(1) <> l1Receiver.io.out
  for ((bop, out) <- bops.zip(pftArb.io.in.drop(2))) {
    out.valid         := bop.io.req.valid
    out.bits.address  := bop.io.req.bits.address
    out.bits.unique   := bop.io.req.bits.unique
    out.bits.source   := bop.io.req.bits.prefetchSource
    out.bits.traceTag := bop.io.req.bits.traceTag
    bop.io.req.ready  := out.ready
  }
  pftOut.valid    := pftArb.io.out.valid
  pftOut.bits     := pftArb.io.out.bits
  val pftFromBOP   = pftOut.valid && pftArb.io.chosen >= 2.U
  val pftSet       = CacheAddress.set(pftOut.bits.address, p)
  val pftTag       = CacheAddress.tag(pftOut.bits.address, p)
  val pftConflicts = Wire(Vec(sliceCount, Bool()))
  mmio.io.l2NodeId   := io.l2NodeId
  mmio.io.homeNodeId := io.homeNodeId
  for ((slice, i) <- slices.zipWithIndex) {
    slice.io.directorySet   := io.directorySet
    slice.io.directoryWay   := io.directoryWay
    io.directoryEntries(i)  := slice.io.directoryEntry
    io.dataStorageLines(i)  := slice.io.dataStorageEntry.asUInt
    io.dataStorageErrors(i) := slice.io.dataStorageError
    slice.io.sliceId        := i.U
    slice.io.l2NodeId       := io.l2NodeId
    slice.io.homeNodeId     := io.homeNodeId
    slice.io.vaddr          := io.vaddr
    slice.io.vaddrValid.foreach(_ := io.vaddrValid.get)
    slice.io.flush          := io.flush
  }
  io.flushDone       := slices.map(_.io.flushDone).reduce(_ && _)

  val reqSel       = io.req.bits.addr(7, 6)
  val reqIsMMIO    = io.req.bits.opcode === CompactCHIOpcode.Req.ReadNoSnp ||
    io.req.bits.opcode === CompactCHIOpcode.Req.WriteNoSnpPtl ||
    io.req.bits.opcode === CompactCHIOpcode.Req.WriteNoSnpFull
  val allowMMIO    = Wire(Bool())
  val reqOffered   = RegInit(false.B)
  when(io.req.valid && !io.req.ready && !io.flush)(reqOffered := true.B)
  when(io.req.fire)(reqOffered                                := false.B)
  val admitReq     = reqIsMMIO || !io.flush || reqOffered
  val pftOffered   = RegInit(false.B)
  when(pftOut.valid && !pftOut.ready && !io.flush)(pftOffered := true.B)
  when(pftArb.io.out.fire)(pftOffered                         := false.B)
  val admitPft     = !io.flush || pftOffered
  val evtSel       = io.evt.bits.addr(7, 6)
  val pftSel       = pftOut.bits.address(7, 6)
  // Before offering a BOP request, leave room for demand at the target slice.
  // A held offer and all non-BOP sources keep their existing handshake.
  val pftPressure  =
    if (prefetchConfig.localBopMshrReserve == 0) false.B
    else {
      val limit = (p.mshrCount - prefetchConfig.localBopMshrReserve).U
      VecInit(slices.map(slice => PopCount(slice.io.msInfo.map(_.valid)) >= limit))(pftSel)
    }
  val dropLocalPft = pftFromBOP && !pftOffered && (pftConflicts(pftSel) || pftPressure)
  pftArb.io.out.ready := pftOut.ready || dropLocalPft
  for (((slice, i), conflict) <- slices.zipWithIndex.zip(pftConflicts)) {
    conflict                    := slice.io.queuedPrefetchHit ||
      slice.io.msInfo
        .map(m =>
          m.valid &&
            m.bits.set === pftSet && m.bits.tag === pftTag
        )
        .reduce(_ || _)
    slice.io.req.valid          := io.req.valid && !reqIsMMIO && admitReq && reqSel === i.U
    slice.io.req.bits           := io.req.bits
    slice.io.evt.valid          := io.evt.valid && evtSel === i.U
    slice.io.evt.bits           := io.evt.bits
    slice.io.prefetchTask.valid := pftOut.valid && admitPft && pftSel === i.U && !dropLocalPft
    slice.io.prefetchTask.bits  := pftOut.bits
    slice.io.mayCancelHint      := pftArb.io.chosen =/= 0.U
  }
  mmio.io.req.valid := io.req.valid && reqIsMMIO && allowMMIO
  mmio.io.req.bits := io.req.bits
  io.req.ready := admitReq && Mux(
    reqIsMMIO,
    mmio.io.req.ready && allowMMIO,
    Mux1H(UIntToOH(reqSel, sliceCount), slices.map(_.io.req.ready)),
  )
  io.evt.ready := Mux1H(UIntToOH(evtSel, sliceCount), slices.map(_.io.evt.ready))
  pftOut.ready := admitPft && Mux1H(UIntToOH(pftSel, sliceCount), slices.map(_.io.prefetchTask.ready))
  io.prefetchTraining.valid := bops.nonEmpty.B && trainArb.io.out.fire
  io.prefetchTraining.bits := trainArb.io.out.bits
  io.prefetchCompleted.valid := bops.nonEmpty.B && feedbackArb.io.out.fire
  io.prefetchCompleted.bits := feedbackArb.io.out.bits
  io.prefetchTrainingDropped := (if (bops.nonEmpty) {
                                   VecInit(slices.map(_.io.prefetchTrainDropped)).asUInt
                                 } else 0.U)
  io.prefetchDelayedTrainingDropped := bops.map(_.io.trainingDropped).foldLeft(false.B)(_ || _)
  val canceledHint = slices.map(_.io.canceledHint).reduce(_ || _)
  io.prefetchDropped.valid := dropLocalPft || canceledHint
  io.prefetchDropped.bits := pftOut.bits
  if (bops.nonEmpty) {
    io.prefetchIssued.valid := slices.map(_.io.prefetchTask.fire).reduce(_ || _) && !canceledHint
    io.prefetchIssued.bits  := pftOut.bits
  } else {
    io.prefetchIssued := 0.U.asTypeOf(Valid(new PrefetchReq(p)))
  }
  assert(!(io.prefetchIssued.valid && io.prefetchDropped.valid), "prefetch issue and drop must be mutually exclusive")

  def upstreamEncoded(local: UInt, slice: Int): UInt   =
    Cat(0.U(upstreamPrefixBits.W), slice.U(sliceBits.W), local(upstreamLocalBits - 1, 0))
  def downstreamEncoded(local: UInt, slice: Int): UInt =
    Cat(0.U(downstreamPrefixBits.W), 0.U(1.W), slice.U(sliceBits.W), local(downstreamLocalBits - 1, 0))

  val upRspArb    = Module(new StableArbiter(new CompactCHIDownRspFlit(c), sliceCount + 1))
  val upDatArb    = Module(new StableArbiter(new CompactCHIDownDatFlit(c), sliceCount + 1))
  val upSnpArb    = Module(new StableArbiter(new CompactCHISnpFlit(c), sliceCount))
  val downReqArb  = Module(new RoundRobinArbiter(new chi.CHIREQ(d), sliceCount + 1))
  // Downstream TXRSP/TXDAT rotate like CoupledL2 fastArb; a stalled flit stays selected.
  val downRspArb  = Module(new RoundRobinArbiter(new chi.CHIRSP(d), sliceCount))
  val downDatArb  = Module(new RoundRobinArbiter(new chi.CHIDAT(d), sliceCount + 1))
  val linkMonitor = Module(new anserl2.chi.LinkMonitor(d, txSourceReady = false, enableL2Flush = true))
  linkMonitor.io.nodeID := io.l2NodeId
  // SPEC: IHI0050E.b §15.2/15.2.1: finish the four-phase handshake and
  // drain existing transactions before leaving coherency. This is caller
  // policy; the copied LinkMonitor state/credit/sysco equations are unchanged.
  val exitcoRequested = RegInit(false.B)
  val coherentReady   = linkMonitor.io.out.syscoreq && linkMonitor.io.out.syscoack
  val pendingMMIO     = io.req.valid && reqIsMMIO
  val txIdle          = !slices
    .map(s => s.io.downReq.valid || s.io.downTxRsp.valid || s.io.downTxDat.valid)
    .reduce(_ || _) && !mmio.io.busy && !pendingMMIO
  val coherenceStable = linkMonitor.io.out.syscoreq === linkMonitor.io.out.syscoack &&
    linkMonitor.io.out.syscoreq === !exitcoRequested
  when(coherenceStable)(exitcoRequested := io.flush && io.flushDone && txIdle)
  linkMonitor.io.exitco := exitcoRequested
  // A newly offered MMIO request can request link reactivation while flush
  // remains high; it is not accepted until the exit intent has been cleared.
  allowMMIO := !exitcoRequested
  io.chi <> linkMonitor.io.out

  for (((slice, i), conflict) <- slices.zipWithIndex.zip(pftConflicts)) {
    upRspArb.io.in(i).valid     := slice.io.upRsp.valid
    upRspArb.io.in(i).bits      := slice.io.upRsp.bits
    upRspArb.io.in(i).bits.dbID := Mux(
      slice.io.upRsp.bits.opcode === CompactCHIOpcode.Rsp.CompStash,
      0.U,
      upstreamEncoded(slice.io.upRsp.bits.dbID, i),
    )
    slice.io.upRsp.ready        := upRspArb.io.in(i).ready

    upDatArb.io.in(i).valid     := slice.io.upDat.valid
    upDatArb.io.in(i).bits      := slice.io.upDat.bits
    upDatArb.io.in(i).bits.dbID := upstreamEncoded(slice.io.upDat.bits.dbID, i)
    slice.io.upDat.ready        := upDatArb.io.in(i).ready

    upSnpArb.io.in(i).valid      := slice.io.upSnp.valid
    upSnpArb.io.in(i).bits       := slice.io.upSnp.bits
    upSnpArb.io.in(i).bits.txnID := upstreamEncoded(slice.io.upSnp.bits.txnID, i)
    slice.io.upSnp.ready         := upSnpArb.io.in(i).ready

    // SPEC: IHI0050E.b §15.2.1: cache-enabling requests wait for coherency.
    downReqArb.io.in(i).valid      := slice.io.downReq.valid && coherentReady
    downReqArb.io.in(i).bits       := slice.io.downReq.bits
    downReqArb.io.in(i).bits.txnID := downstreamEncoded(slice.io.downReq.bits.txnID, i)
    slice.io.downReq.ready         := downReqArb.io.in(i).ready && coherentReady

    downRspArb.io.in(i) <> slice.io.downTxRsp
    downDatArb.io.in(i) <> slice.io.downTxDat
  }
  upRspArb.io.in(sliceCount)     <> mmio.io.upRsp
  upDatArb.io.in(sliceCount)     <> mmio.io.upDat
  downReqArb.io.in(sliceCount)   <> mmio.io.downReq
  downDatArb.io.in(sliceCount)   <> mmio.io.downTxDat
  io.upRsp                       <> upRspArb.io.out
  io.upDat                       <> upDatArb.io.out
  io.upSnp                       <> upSnpArb.io.out
  linkMonitor.io.in.tx.req.valid := downReqArb.io.out.valid
  linkMonitor.io.in.tx.req.bits  := downReqArb.io.out.bits
  downReqArb.io.out.ready        := linkMonitor.io.in.tx.req.ready
  linkMonitor.io.in.tx.rsp.valid := downRspArb.io.out.valid
  linkMonitor.io.in.tx.rsp.bits  := downRspArb.io.out.bits
  downRspArb.io.out.ready        := linkMonitor.io.in.tx.rsp.ready
  linkMonitor.io.in.tx.dat.valid := downDatArb.io.out.valid
  linkMonitor.io.in.tx.dat.bits  := downDatArb.io.out.bits
  downDatArb.io.out.ready        := linkMonitor.io.in.tx.dat.ready
  // Legacy decoupled views observe the same pre-link flits. They do not
  // participate in the active handshake; the CHI link owns backpressure.
  io.downReq.valid               := downReqArb.io.out.valid
  io.downReq.bits                := downReqArb.io.out.bits
  io.downTxRsp.valid             := downRspArb.io.out.valid
  io.downTxRsp.bits              := downRspArb.io.out.bits
  io.downTxDat.valid             := downDatArb.io.out.valid
  io.downTxDat.bits              := downDatArb.io.out.bits
  // The three decoupled views are retained as a direct test/harness view of
  // the same CHI flits; the physical `chi` link remains the active boundary.

  val upRspSlice            = CompactChiIdLayout.slice(io.upRspIn.bits.txnID, upstreamLocalBits, sliceBits)
  val upDatSlice            = CompactChiIdLayout.slice(io.upDatIn.bits.txnID, upstreamLocalBits, sliceBits)
  val upstreamRspRouteValid =
    CompactChiIdLayout.cacheableValid(io.upRspIn.bits.txnID, c.dbidBits, upstreamLocalBits, sliceBits)
  val upstreamDatMmioValid  = CompactChiIdLayout.mmioValid(io.upDatIn.bits.txnID, c.dbidBits, mmioLocalBits)
  val upstreamDatRouteValid = upstreamDatMmioValid ||
    CompactChiIdLayout.cacheableValid(io.upDatIn.bits.txnID, c.dbidBits, upstreamLocalBits, sliceBits)
  assert(!io.upRspIn.valid || upstreamRspRouteValid, "upstream RSP DBID has an illegal namespace/prefix")
  assert(!io.upDatIn.valid || upstreamDatRouteValid, "upstream DAT DBID has an illegal namespace/prefix")
  for (((slice, i), conflict) <- slices.zipWithIndex.zip(pftConflicts)) {
    slice.io.upRspIn.valid      := io.upRspIn.valid && upstreamRspRouteValid && upRspSlice === i.U
    slice.io.upRspIn.bits       := io.upRspIn.bits
    slice.io.upRspIn.bits.txnID := io.upRspIn.bits.txnID(upstreamLocalBits - 1, 0)
    slice.io.upDatIn.valid      := io.upDatIn.valid && !upstreamDatMmioValid && upstreamDatRouteValid && upDatSlice === i.U
    slice.io.upDatIn.bits       := io.upDatIn.bits
    slice.io.upDatIn.bits.txnID := io.upDatIn.bits.txnID(upstreamLocalBits - 1, 0)
  }
  io.upRspIn.ready := Mux(
    upstreamRspRouteValid,
    Mux1H(UIntToOH(upRspSlice, sliceCount), slices.map(_.io.upRspIn.ready)),
    true.B,
  )
  mmio.io.upDatIn.valid := io.upDatIn.valid && upstreamDatMmioValid
  mmio.io.upDatIn.bits  := io.upDatIn.bits
  io.upDatIn.ready      := Mux(
    upstreamDatRouteValid,
    Mux(
      upstreamDatMmioValid,
      mmio.io.upDatIn.ready,
      Mux1H(UIntToOH(upDatSlice, sliceCount), slices.map(_.io.upDatIn.ready)),
    ),
    true.B,
  )

  val downRspLink = linkMonitor.io.in.rx.rsp
  val downDatLink = linkMonitor.io.in.rx.dat
  val downSnpLink = linkMonitor.io.in.rx.snp
  val downRsp     = Wire(Decoupled(new chi.CHIRSP(d)))
  val downDat     = Wire(Decoupled(new chi.CHIDAT(d)))
  val downSnp     = Wire(Decoupled(new chi.CHISNP(d)))
  // Physical CHI is the sole active receive boundary. Legacy input pins
  // remain inert for interface compatibility; test stimuli use a Home link.
  downRsp          <> downRspLink
  downDat          <> downDatLink
  downSnp          <> downSnpLink
  io.downRsp.ready := false.B
  io.downDat.ready := false.B
  io.downSnp.ready := false.B
  val downRspSlice            = CompactChiIdLayout.slice(downRsp.bits.txnID, downstreamLocalBits, sliceBits)
  val downDatSlice            = CompactChiIdLayout.slice(downDat.bits.txnID, downstreamLocalBits, sliceBits)
  val downstreamRspCacheValid =
    CompactChiIdLayout.cacheableValid(downRsp.bits.txnID, d.txnIdBits, downstreamLocalBits, sliceBits)
  val downstreamDatCacheValid =
    CompactChiIdLayout.cacheableValid(downDat.bits.txnID, d.txnIdBits, downstreamLocalBits, sliceBits)
  val downstreamRspMmioValid  = CompactChiIdLayout.mmioValid(downRsp.bits.txnID, d.txnIdBits, mmioLocalBits)
  val downstreamDatMmioValid  = CompactChiIdLayout.mmioValid(downDat.bits.txnID, d.txnIdBits, mmioLocalBits)
  val isPCrdGrant             = downRsp.bits.opcode === DownstreamResponseOpcode.PCrdGrant
  val downstreamRspRouteValid = isPCrdGrant || downstreamRspCacheValid || downstreamRspMmioValid
  val downstreamDatRouteValid = downstreamDatCacheValid || downstreamDatMmioValid
  assert(!downRsp.valid || downstreamRspRouteValid, "downstream RSP TxnID has an illegal namespace/prefix")
  assert(!downDat.valid || downstreamDatRouteValid, "downstream DAT TxnID has an illegal namespace/prefix")
  val downRspMMIO             = downstreamRspMmioValid
  val downDatMMIO             = downstreamDatMmioValid
  val credits                 = Module(new RetryOwnerCtl(d, p, p.mmioBridgeSize))
  credits.io.retry.valid     := downRsp.fire &&
    downRsp.bits.opcode === DownstreamResponseOpcode.RetryAck
  credits.io.retry.bits      := downRsp.bits
  credits.io.pCrdGrant.valid := downRsp.valid && isPCrdGrant
  credits.io.pCrdGrant.bits  := downRsp.bits
  val creditSlice    = credits.io.routed.bits.owner(downstreamLocalBits + sliceBits - 1, downstreamLocalBits)
  val creditMmio     = credits.io.routed.bits.owner >= (1 << (downstreamLocalBits + sliceBits)).U
  val creditMmioId   = credits.io.routed.bits.owner - (1 << (downstreamLocalBits + sliceBits)).U
  val dispatchCredit = credits.io.routed.valid && !(downRsp.valid && !isPCrdGrant)
  credits.io.routed.ready    := !(downRsp.valid && !isPCrdGrant) &&
    Mux(creditMmio, mmio.io.downRsp.ready, Mux1H(UIntToOH(creditSlice, sliceCount), slices.map(_.io.downRsp.ready)))
  for (((slice, i), conflict) <- slices.zipWithIndex.zip(pftConflicts)) {
    slice.io.downRsp.valid      := (downRsp.valid && !downRspMMIO && !isPCrdGrant && downstreamRspCacheValid && downRspSlice === i.U) ||
      (dispatchCredit && !creditMmio && creditSlice === i.U)
    slice.io.downRsp.bits       := Mux(dispatchCredit, credits.io.routed.bits.pCrdGrant, downRsp.bits)
    slice.io.downRsp.bits.txnID := Mux(
      dispatchCredit,
      credits.io.routed.bits.owner(downstreamLocalBits - 1, 0),
      downRsp.bits.txnID(downstreamLocalBits - 1, 0),
    )
    slice.io.downDat.valid      := downDat.valid && !downDatMMIO && downstreamDatCacheValid && downDatSlice === i.U
    slice.io.downDat.bits       := downDat.bits
    slice.io.downDat.bits.txnID := downDat.bits.txnID(downstreamLocalBits - 1, 0)
  }
  mmio.io.downRsp.valid      := (downRsp.valid && downRspMMIO && !isPCrdGrant) ||
    (dispatchCredit && creditMmio)
  mmio.io.downRsp.bits       := Mux(dispatchCredit, credits.io.routed.bits.pCrdGrant, downRsp.bits)
  mmio.io.downRsp.bits.txnID := Mux(
    dispatchCredit,
    CompactChiIdLayout.mmioEncoded(creditMmioId(mmioLocalBits - 1, 0), d.txnIdBits, mmioLocalBits),
    downRsp.bits.txnID,
  )
  mmio.io.downDat.valid      := downDat.valid && downDatMMIO
  mmio.io.downDat.bits       := downDat.bits
  downRsp.ready              := Mux(
    isPCrdGrant,
    credits.io.pCrdGrant.ready,
    Mux(
      downRspMMIO,
      mmio.io.downRsp.ready,
      Mux(downstreamRspCacheValid, Mux1H(UIntToOH(downRspSlice, sliceCount), slices.map(_.io.downRsp.ready)), true.B),
    ),
  )
  downDat.ready              := Mux(
    downDatMMIO,
    mmio.io.downDat.ready,
    Mux(downstreamDatCacheValid, Mux1H(UIntToOH(downDatSlice, sliceCount), slices.map(_.io.downDat.ready)), true.B),
  )

  // Downstream Snoop enters through the link layer and is routed by slice bits.
  val downSnpSlice = downSnp.bits.addr(4, 3)
  for (((slice, i), conflict) <- slices.zipWithIndex.zip(pftConflicts)) {
    slice.io.downSnp.valid := downSnp.valid && downSnpSlice === i.U
    slice.io.downSnp.bits  := downSnp.bits
  }
  downSnp.ready := Mux1H(UIntToOH(downSnpSlice, sliceCount), slices.map(_.io.downSnp.ready))

  // Pure observation: never feed resource summaries into functional admission.
  val observedFields = io.resources.elements.keys.filterNot(Set("ready", "queues"))
  for (field <- observedFields) {
    io.resources.elements(field) := slices.map(_.io.resources.elements(field).asUInt).reduce(_ +& _)
  }
  io.resources.queues := slices.map(_.io.resources.queues).reduce(_ +& _) +& queuedBOPTraining
  io.resources.ready       := slices.map(_.io.resources.ready).reduce(_ && _)
  io.resources.retryOwners := credits.io.ownerCount
  io.resources.credits     := credits.io.creditCount
  io.resources.controllers := slices.map(_.io.resources.controllers).reduce(_ +& _) +&
    PopCount(
      Seq(
        mmio.io.busy,
        bops.map(_.io.busy).foldLeft(false.B)(_ || _),
        trainArb.io.held,
        feedbackArb.io.held,
        reqOffered,
        pftOffered,
        pftArb.io.held,
        upRspArb.io.held,
        upDatArb.io.held,
        upSnpArb.io.held,
        downReqArb.io.held,
        downRspArb.io.held,
        downDatArb.io.held,
      )
    )
  if (debug.ChiselDB.isEnabled) {
    debug.CacheTrace.transfer("CchiReq", io.req, clock, reset)
    debug.CacheTrace.transfer("CchiEvt", io.evt, clock, reset)
    debug.CacheTrace.transfer("CchiRxRsp", io.upRspIn, clock, reset)
    debug.CacheTrace.transfer("CchiRxDat", io.upDatIn, clock, reset)
    debug.CacheTrace.transfer("CchiTxRsp", io.upRsp, clock, reset)
    debug.CacheTrace.transfer("CchiTxDat", io.upDat, clock, reset)
    debug.CacheTrace.transfer("CchiSnp", io.upSnp, clock, reset)
    val resourceTable = debug.ChiselDB.createTable("L2Resources", new ResourceStatus(p, sliceCount), basicDB = true)
    resourceTable.log(io.resources, true.B, "L2", clock, reset)
    val pf            = Wire(new debug.CacheTrace.PrefetchCycle(p, sliceCount))
    pf.trainingDropped        := io.prefetchTrainingDropped
    pf.delayedTrainingDropped := io.prefetchDelayedTrainingDropped
    pf.train                  := io.prefetchTraining; pf.issue   := io.prefetchIssued
    pf.drop                   := io.prefetchDropped; pf.complete := io.prefetchCompleted
    debug.ChiselDB
      .createTable("L2Prefetch", pf.cloneType, basicDB = true)
      .log(pf, true.B, "L2", clock, reset)
  }
  debug.CacheTrace.physical(io.chi, d, io.l2NodeId, clock, reset)
}
