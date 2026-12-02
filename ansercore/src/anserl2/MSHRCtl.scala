/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._

import chisel3._
import chisel3.util._

/** MSHR allocation table and the address/way information broadcast to ingress logic. Each entry keeps its task,
  * directory snapshot, and the MSHRState progress bitmap; data lives in RefillBuffer/WriteBackBuffer, keyed by the
  * entry id. Auxiliary context registers (beat masks, response routing, retry context) follow the MSHR doc storage
  * organization.
  */
class MSHRCtl(c: CompactCHIParams, d: ChiParams, p: CacheParams) extends Module {
  val io = IO(new Bundle {
    val sliceId              = Input(UInt(p.sliceBits.W))
    val mshrAlloc_s3         = Flipped(Valid(new MSHRRequest(p)))
    val mshrAllocPtr         = Output(UInt(p.mshrBits.W))
    val free                 = Input(Vec(p.mshrCount, Bool()))
    val msInfo               = Output(Vec(p.mshrCount, Valid(new MSHRInfo(p))))
    val chiTXREQTask         = Decoupled(new TaskBundle(p))
    val chiTXRSP             = Decoupled(new chi.CHIRSP(d))
    val chiRXRSP             = Input(Valid(new chi.CHIRSP(d)))
    val chiRXDAT             = Input(Valid(new chi.CHIDAT(d)))
    val replResp             = Input(Valid(new ReplacerResult(p)))
    val mshrTask             = Decoupled(new TaskBundle(p))
    val aMergeTask           = Input(Valid(new AMergeTask(p)))
    val victimBlockedRefills = Option.when(p.observeReplayStalls)(Output(UInt(Widths.index(p.mshrCount + 1).W)))
    val refillWrite          = Output(Valid(new MSHRBufWrite(p)))
    val cchiSnoopTask        = Decoupled(new CCHISnoopTask(c))
    val snpResp              = Input(Valid(new CCHISnoopResp(c)))
    val snpDataResp          = Input(Valid(new CCHIDataResp(c)))
    val snoopAllocation      = Input(Valid(new SnoopAllocation(p)))
    val nestedwb             = Input(Valid(new NestedWriteback(p)))
    val nestedwbDataId       = Output(Valid(UInt(p.wbbBits.W)))
    val nestedSnoopPending   = Input(Vec(p.mshrCount, Bool()))
    val wbfInfo              = Input(Vec(p.wbbReserved, Valid(new WBBInfo(p))))
    val upRespInfo           = Input(Vec(p.mshrCount, Valid(new UpstreamRespInfo(p))))
    val victimDataReady      = Input(Valid(UInt(p.mshrBits.W)))
    val victimDataDone       = Input(Valid(UInt(p.mshrBits.W)))
    val victimInvalidateDone = Input(Valid(UInt(p.mshrBits.W)))
    val count                = Output(UInt(Widths.index(p.mshrCount + 1).W))
    val queued               = Output(UInt(3.W))
    val block                = Output(new BlockInfo)
  })

  val validReg = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val taskReg  = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U.asTypeOf(new TaskBundle(p)))))
  val dirReg   = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U.asTypeOf(new DirResult(p)))))
  val stateReg = RegInit(VecInit(Seq.fill(p.mshrCount)(MSHRState.allDone)))

  // Auxiliary context (MSHR doc 5): beat masks, response routing, retry and
  // victim bookkeeping. None of these are progress bits.
  val dataMaskReg                = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U(p.beatCount.W))))
  val refillDirtyReg             = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val cleanUniqueDataReg         = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val snoopDataMaskReg           = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U(p.beatCount.W))))
  val snoopDataIdReg             = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U(p.wbbBits.W))))
  val victimPendingReg           = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val victimCompleteReg          = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  // A failed replacement WriteBack still deallocates its old directory mapping.
  // This obligation is independent of the target request's denied replay.
  val victimInvalidatePendingReg = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val victimInvalidateSentReg    = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val victimDataReadyReg         = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  // A critical refill beat may be sent upstream before the full line is ready.
  // This is separate from s_refill: the latter remains the full-line replay.
  val earlySentReg               = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val replProbeSentReg           = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val copySnoopSentReg           = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val captureVictimReg           = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val victimTgtReg               = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U(d.nodeIdBits.W))))
  val victimTxnReg               = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U(d.dbidBits.W))))
  val rcompackTgtReg             = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U(d.nodeIdBits.W))))
  val rcompackTxnReg             = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U(d.dbidBits.W))))
  // Lower response contexts: CompData accumulates read TraceTag; separated/Comp
  // completion replaces it. Victim Comp and CompDBIDResp own distinct tags.
  val readAckTraceReg            = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val victimAckTraceReg          = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val copybackTraceReg           = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val retryPendingReg            = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val retryVictimReg             = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val victimOpcodeReg            = RegInit(VecInit(Seq.fill(p.mshrCount)(DownstreamOpcode.Evict)))
  val txReqOpcodeReg             = RegInit(VecInit(Seq.fill(p.mshrCount)(DownstreamOpcode.ReadNotSharedDirty)))
  val victimLikelySharedReg      = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val reissueArmedReg            = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val retryReissueReg            = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val retrySrcReg                = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U(d.nodeIdBits.W))))
  val retryPCrdReg               = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U(4.W))))
  val mergeReg                   = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  // The requester's alias differs from the alias the client last used: the
  // Snoop must invalidate the stale alias rather than downgrade it.
  val aliasMismatchReg           = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val deniedReg                  = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val corruptReg                 = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  // Latch MainPipe replay completion so an entry cannot retire early.
  val replayDoneReg              = RegInit(VecInit(Seq.fill(p.mshrCount)(false.B)))
  val retryCountReg              = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U(2.W))))
  val backoffReg                 = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U(5.W))))
  val retryWaysReg               = RegInit(VecInit(Seq.fill(p.mshrCount)((BigInt(1) << p.ways) - 1).map(_.U(p.ways.W))))
  for (i <- 0 until p.mshrCount) {
    when(validReg(i) && backoffReg(i) =/= 0.U)(backoffReg(i) := backoffReg(i) - 1.U)
  }
  val txReqQueue                 = Module(new Queue(new TaskBundle(p), 1, flow = true))
  val replayQueue                = Module(new Queue(new TaskBundle(p), 1, flow = true))
  val snoopQueue                 = Module(new Queue(new CCHISnoopTask(c), 1, flow = true))
  val compAckQueue               = Module(
    new Queue(
      new Bundle {
        val owner = UInt(p.mshrBits.W)
        val write = Bool()
        val flit  = new chi.CHIRSP(d)
      },
      1,
      flow = true,
    )
  )
  io.queued := txReqQueue.io.count +& replayQueue.io.count +& snoopQueue.io.count +& compAckQueue.io.count
  io.chiTXREQTask           <> txReqQueue.io.deq
  io.mshrTask               <> replayQueue.io.deq
  io.cchiSnoopTask          <> snoopQueue.io.deq
  io.chiTXRSP.valid         := compAckQueue.io.deq.valid
  io.chiTXRSP.bits          := 0.U.asTypeOf(new chi.CHIRSP(d))
  when(compAckQueue.io.deq.valid) {
    io.chiTXRSP.bits := compAckQueue.io.deq.bits.flit
  }
  compAckQueue.io.deq.ready := io.chiTXRSP.ready

  val pendingWbf   = VecInit(
    (0 until p.mshrCount).map(i =>
      io.wbfInfo
        .map(w =>
          w.valid && w.bits.set === taskReg(i).set &&
            (w.bits.tag === taskReg(i).tag || stateReg(i).w_replResp && w.bits.tag === dirReg(i).tag)
        )
        .reduce(_ || _)
    )
  )
  val retireNow    = Wire(Vec(p.mshrCount, Bool()))
  for (i <- 0 until p.mshrCount) {
    // Retire only after every required send, receive, Victim, nested-Snoop,
    // and MainPipe replay obligation has completed.
    retireNow(i) := validReg(i) && stateReg(i).willFree &&
      !victimPendingReg(i) && !victimInvalidatePendingReg(i) && !pendingWbf(i) &&
      !io.nestedSnoopPending(i) && (replayDoneReg(i) || io.free(i))
  }
  val available    = VecInit((0 until p.mshrCount).map(i => !validReg(i) || retireNow(i)))
  val hasAvailable = available.asUInt.orR
  val allocPtr     = PriorityEncoder(available)
  io.mshrAllocPtr := allocPtr

  val allocTask = io.mshrAlloc_s3.bits.task
  val allocDir  = io.mshrAlloc_s3.bits.dirResult
  when(io.mshrAlloc_s3.valid && hasAvailable) {
    validReg(allocPtr)                   := true.B
    taskReg(allocPtr)                    := allocTask
    dirReg(allocPtr)                     := allocDir
    stateReg(allocPtr)                   := MSHRState.allocState(allocTask, allocDir, p)
    when(allocTask.denied || allocDir.error) {
      stateReg(allocPtr).s_txreq          := true.B
      stateReg(allocPtr).s_reissue        := true.B
      stateReg(allocPtr).s_rcompack       := true.B
      stateReg(allocPtr).w_compfirst      := true.B
      stateReg(allocPtr).w_complast       := true.B
      stateReg(allocPtr).w_comp           := true.B
      stateReg(allocPtr).w_replResp       := true.B
      stateReg(allocPtr).s_rsnoop         := true.B
      stateReg(allocPtr).s_psnoop         := true.B
      stateReg(allocPtr).w_rsnoopackfirst := true.B
      stateReg(allocPtr).w_rsnoopacklast  := true.B
      stateReg(allocPtr).w_psnoopackfirst := true.B
      stateReg(allocPtr).w_psnoopacklast  := true.B
      stateReg(allocPtr).s_victimreq      := true.B
      stateReg(allocPtr).w_victimresp     := true.B
      stateReg(allocPtr).s_cbwrdata       := true.B
      stateReg(allocPtr).s_cmometaw       := true.B
    }
    dataMaskReg(allocPtr)                := 0.U
    refillDirtyReg(allocPtr)             := false.B
    cleanUniqueDataReg(allocPtr)         := false.B
    snoopDataMaskReg(allocPtr)           := 0.U
    victimPendingReg(allocPtr)           := false.B
    victimCompleteReg(allocPtr)          := false.B
    victimInvalidatePendingReg(allocPtr) := false.B
    victimInvalidateSentReg(allocPtr)    := false.B
    victimDataReadyReg(allocPtr)         := false.B
    earlySentReg(allocPtr)               := false.B
    replProbeSentReg(allocPtr)           := false.B
    copySnoopSentReg(allocPtr)           := false.B
    captureVictimReg(allocPtr)           := false.B
    victimTgtReg(allocPtr)               := 0.U
    victimTxnReg(allocPtr)               := 0.U
    txReqOpcodeReg(allocPtr)             := DownstreamOpcode.ReadNotSharedDirty
    rcompackTgtReg(allocPtr)             := 0.U
    rcompackTxnReg(allocPtr)             := 0.U
    readAckTraceReg(allocPtr)            := allocTask.traceTag
    victimAckTraceReg(allocPtr)          := false.B
    copybackTraceReg(allocPtr)           := false.B
    retryPendingReg(allocPtr)            := false.B
    retryVictimReg(allocPtr)             := false.B
    reissueArmedReg(allocPtr)            := false.B
    retryReissueReg(allocPtr)            := false.B
    mergeReg(allocPtr)                   := false.B
    aliasMismatchReg(allocPtr)           := allocTask.channel === TaskChannel.Req &&
      InternalOpcode.needsCompAck(allocTask.opcode) && allocDir.hit && allocDir.meta.client &&
      Alias.mismatch(allocDir.meta.alias, allocTask.alias, p)
    replayDoneReg(allocPtr)              := false.B
    retryCountReg(allocPtr)              := 0.U
    backoffReg(allocPtr)                 := 0.U
    retryWaysReg(allocPtr)               := Fill(p.ways, 1.U(1.W))
    when(
      !allocTask.denied && !allocDir.error && allocDir.hit && InternalOpcode.isCmo(allocTask.opcode) &&
        allocDir.meta.state =/= CacheState.I &&
        (allocTask.opcode === InternalOpcode.CleanInvalid ||
          allocTask.opcode === InternalOpcode.CleanShared && allocDir.meta.state === CacheState.UD)
    ) {
      victimPendingReg(allocPtr) := true.B
    }
  }
  for (i <- 0 until p.mshrCount) {
    when(
      validReg(i) && io.free(i) &&
        !(io.mshrAlloc_s3.valid && hasAvailable && allocPtr === i.U)
    ) {
      replayDoneReg(i) := true.B
    }
    when(retireNow(i) && !(io.mshrAlloc_s3.valid && hasAvailable && allocPtr === i.U)) {
      validReg(i)                   := false.B
      stateReg(i)                   := MSHRState.allDone
      dataMaskReg(i)                := 0.U
      snoopDataMaskReg(i)           := 0.U
      victimPendingReg(i)           := false.B
      victimCompleteReg(i)          := false.B
      victimInvalidatePendingReg(i) := false.B
      victimInvalidateSentReg(i)    := false.B
      victimDataReadyReg(i)         := false.B
      earlySentReg(i)               := false.B
      replProbeSentReg(i)           := false.B
      victimTgtReg(i)               := 0.U
      victimTxnReg(i)               := 0.U
      txReqOpcodeReg(i)             := DownstreamOpcode.ReadNotSharedDirty
      rcompackTgtReg(i)             := 0.U
      rcompackTxnReg(i)             := 0.U
      retryPendingReg(i)            := false.B
      reissueArmedReg(i)            := false.B
      retryReissueReg(i)            := false.B
      mergeReg(i)                   := false.B
      aliasMismatchReg(i)           := false.B
      replayDoneReg(i)              := false.B
    }
  }

  val nestedMatches  = VecInit((0 until p.mshrCount).map { i =>
    val mayReplace = taskReg(i).channel === TaskChannel.Req &&
      (InternalOpcode.isRead(taskReg(i).opcode) || InternalOpcode.isStash(taskReg(i).opcode) ||
        taskReg(i).opcode === InternalOpcode.MakeUnique)
    validReg(i) && dirReg(i).meta.state =/= CacheState.I &&
    taskReg(i).set === io.nestedwb.bits.set && dirReg(i).tag === io.nestedwb.bits.tag &&
    stateReg(i).w_replResp && (stateReg(i).s_cmoresp || dirReg(i).hit) &&
    (mayReplace || dirReg(i).hit)
  })
  val nestedHitMatch = VecInit(
    (0 until p.mshrCount).map(i =>
      validReg(i) && dirReg(i).hit && taskReg(i).set === io.nestedwb.bits.set &&
        dirReg(i).tag === io.nestedwb.bits.tag && taskReg(i).channel === TaskChannel.Req
    )
  )
  io.nestedwbDataId.valid := io.nestedwb.valid && io.nestedwb.bits.cSetDirty && nestedMatches.asUInt.orR
  io.nestedwbDataId.bits  := PriorityEncoder(nestedMatches)
  assert(!io.nestedwbDataId.valid || PopCount(nestedMatches) === 1.U, "multiple nested writeback owners")

  when(io.aMergeTask.valid) {
    assert(validReg(io.aMergeTask.bits.id), "prefetch merge targets an invalid MSHR")
    taskReg(io.aMergeTask.bits.id)                      := io.aMergeTask.bits.task
    // Preserve the original lower request while replacing the upstream demand
    // identity. Retry and CompAck producer metadata remain owned by this entry.
    taskReg(io.aMergeTask.bits.id).traceTag             := taskReg(io.aMergeTask.bits.id).traceTag
    taskReg(io.aMergeTask.bits.id).pftResp              := taskReg(io.aMergeTask.bits.id).pftResp
    taskReg(io.aMergeTask.bits.id).prefetchSource       := taskReg(io.aMergeTask.bits.id).prefetchSource
    taskReg(io.aMergeTask.bits.id).prefetchAddress      := taskReg(io.aMergeTask.bits.id).prefetchAddress
    taskReg(io.aMergeTask.bits.id).prefetchTraceTag     := taskReg(io.aMergeTask.bits.id).prefetchTraceTag
    taskReg(io.aMergeTask.bits.id).prefetchMergedDemand := true.B
    mergeReg(io.aMergeTask.bits.id)                     := true.B
  }

  val rxDataInRange   = io.chiRXDAT.bits.txnID < p.mshrCount.U
  val rxId            = io.chiRXDAT.bits.txnID(p.mshrBits - 1, 0)
  val rxDataMatch     = io.chiRXDAT.valid && rxDataInRange && validReg(rxId)
  val rxDataBeatValid = io.chiRXDAT.bits.dataID === 0.U || io.chiRXDAT.bits.dataID === 2.U
  val rxDataBeatMask  = Mux(io.chiRXDAT.bits.dataID === 2.U, 2.U, 1.U)

  io.refillWrite.valid         := rxDataMatch && rxDataBeatValid
  io.refillWrite.bits.id       := rxId
  io.refillWrite.bits.beatMask := rxDataBeatMask
  for (beat <- 0 until p.beatCount) {
    io.refillWrite.bits.data.data(beat) := io.chiRXDAT.bits.data
  }

  when(rxDataMatch && rxDataBeatValid) {
    val nextMask = dataMaskReg(rxId) | rxDataBeatMask
    dataMaskReg(rxId)    := nextMask
    refillDirtyReg(rxId) := refillDirtyReg(rxId) || io.chiRXDAT.bits.resp(2)
    val cleanUniqueBeat = io.chiRXDAT.bits.opcode === DownstreamDataOpcode.CompData &&
      io.chiRXDAT.bits.resp === chi.CHICohStates.UC &&
      io.chiRXDAT.bits.respErr === chi.RespErrEncodings.OK
    cleanUniqueDataReg(rxId)   := cleanUniqueBeat &&
      (!dataMaskReg(rxId).orR || cleanUniqueDataReg(rxId))
    when(io.chiRXDAT.bits.respErr === chi.RespErrEncodings.NDERR)(stateReg(rxId).w_replResp := true.B)
    stateReg(rxId).w_compfirst := true.B
    retryReissueReg(rxId)      := false.B
    when(nextMask === Fill(p.beatCount, 1.U(1.W))) {
      stateReg(rxId).w_complast := true.B
    }
    // CompData embeds the completion; DataSepResp beats only carry data.
    when(io.chiRXDAT.bits.opcode === DownstreamDataOpcode.CompData) {
      stateReg(rxId).w_comp := true.B
      // CompAck routes from the DAT flit: TgtID=HomeNID, TxnID=DBID.
      rcompackTgtReg(rxId)  := io.chiRXDAT.bits.homeNID
      rcompackTxnReg(rxId)  := io.chiRXDAT.bits.dbID
      readAckTraceReg(rxId) := readAckTraceReg(rxId) || io.chiRXDAT.bits.traceTag
    }
  }
  assert(
    !(io.chiRXDAT.valid && rxDataInRange && !validReg(rxId)),
    "downstream data response targets an unallocated MSHR",
  )

  val rxRspInRange = io.chiRXRSP.bits.txnID < p.mshrCount.U
  val rxRspId      = io.chiRXRSP.bits.txnID(p.mshrBits - 1, 0)
  when(io.chiRXRSP.valid && rxRspInRange && validReg(rxRspId)) {
    when(io.chiRXRSP.bits.respErr === chi.RespErrEncodings.NDERR)(stateReg(rxRspId).w_replResp := true.B)
    when(io.chiRXRSP.bits.opcode === DownstreamResponseOpcode.RespSepData) {
      // Completion half of a separated response: CompAck routes from RSP.
      stateReg(rxRspId).w_comp := true.B
      rcompackTgtReg(rxRspId)  := io.chiRXRSP.bits.srcID
      rcompackTxnReg(rxRspId)  := io.chiRXRSP.bits.dbID
      readAckTraceReg(rxRspId) := io.chiRXRSP.bits.traceTag
    }
    when(io.chiRXRSP.bits.opcode === DownstreamResponseOpcode.Comp) {
      when(stateReg(rxRspId).s_victimreq && !stateReg(rxRspId).w_victimresp) {
        // A Victim Evict precedes the CMO TXREQ, so classify this Comp against
        // the Victim context even while the CMO completion remains pending.
        stateReg(rxRspId).w_victimresp := true.B
        when(
          victimOpcodeReg(rxRspId) === DownstreamOpcode.Evict ||
            victimOpcodeReg(rxRspId) === DownstreamOpcode.WriteEvictOrEvict
        ) {
          when(victimOpcodeReg(rxRspId) === DownstreamOpcode.WriteEvictOrEvict) {
            stateReg(rxRspId).s_cbwrdata := true.B
            stateReg(rxRspId).s_wcompack := false.B
            victimTgtReg(rxRspId)        := io.chiRXRSP.bits.srcID
            victimTxnReg(rxRspId)        := io.chiRXRSP.bits.dbID
            victimAckTraceReg(rxRspId)   := io.chiRXRSP.bits.traceTag
          }
          victimPendingReg(rxRspId)  := false.B
          victimCompleteReg(rxRspId) := true.B
          when(!InternalOpcode.isCmo(taskReg(rxRspId).opcode)) {
            stateReg(rxRspId).s_refill := false.B
            replayDoneReg(rxRspId)     := false.B
          }
        }
      }.elsewhen(!stateReg(rxRspId).w_comp) {
        stateReg(rxRspId).w_compfirst := true.B
        retryReissueReg(rxRspId)      := false.B
        stateReg(rxRspId).w_complast  := true.B
        stateReg(rxRspId).w_comp      := true.B
        rcompackTgtReg(rxRspId)       := io.chiRXRSP.bits.srcID
        rcompackTxnReg(rxRspId)       := io.chiRXRSP.bits.dbID
        readAckTraceReg(rxRspId)      := io.chiRXRSP.bits.traceTag
      }
    }
    when(io.chiRXRSP.bits.opcode === DownstreamResponseOpcode.CompDBIDResp) {
      assert(stateReg(rxRspId).s_victimreq, "CompDBIDResp for a victim writeback that was never requested")
      when(stateReg(rxRspId).s_victimreq) {
        stateReg(rxRspId).w_victimresp := true.B
        victimTgtReg(rxRspId)          := io.chiRXRSP.bits.srcID
        victimTxnReg(rxRspId)          := io.chiRXRSP.bits.dbID
        copybackTraceReg(rxRspId)      := io.chiRXRSP.bits.traceTag
        when(
          io.chiRXRSP.bits.respErr === chi.RespErrEncodings.NDERR &&
            victimOpcodeReg(rxRspId) === DownstreamOpcode.WriteBackFull && !dirReg(rxRspId).hit
        ) {
          victimInvalidatePendingReg(rxRspId) := true.B
        }
      }
    }
    when(io.chiRXRSP.bits.opcode === DownstreamResponseOpcode.RetryAck) {
      retryPendingReg(rxRspId) := true.B
      retryVictimReg(rxRspId)  := stateReg(rxRspId).s_victimreq && !stateReg(rxRspId).w_victimresp
      retrySrcReg(rxRspId)     := io.chiRXRSP.bits.srcID
      retryPCrdReg(rxRspId)    := io.chiRXRSP.bits.pCrdType
    }
  }
  assert(!(io.chiRXRSP.valid && rxRspInRange && !validReg(rxRspId)), "downstream response targets an unallocated MSHR")
  when(io.chiRXRSP.valid && io.chiRXRSP.bits.opcode === DownstreamResponseOpcode.PCrdGrant) {
    for (i <- 0 until p.mshrCount) {
      when(
        validReg(i) && retryPendingReg(i) && rxRspId === i.U &&
          retrySrcReg(i) === io.chiRXRSP.bits.srcID &&
          retryPCrdReg(i) === io.chiRXRSP.bits.pCrdType
      ) {
        retryPendingReg(i)    := false.B
        reissueArmedReg(i)    := true.B
        retryReissueReg(i)    := true.B
        when(retryVictimReg(i)) {
          stateReg(i).s_victimreq := false.B
        }.otherwise {
          stateReg(i).s_txreq := false.B
        }
        stateReg(i).s_reissue := false.B
      }
    }
  }

  val compAckCandidates = VecInit(
    (0 until p.mshrCount).map(i =>
      validReg(i) &&
        ((!stateReg(i).s_rcompack && stateReg(i).w_comp && stateReg(i).w_complast) ||
          (stateReg(i).s_rcompack && !stateReg(i).s_wcompack))
    )
  )
  val compAckValid      = compAckCandidates.asUInt.orR
  val compAckId         = PriorityEncoder(compAckCandidates)
  compAckQueue.io.enq.valid      := compAckValid && compAckQueue.io.count === 0.U
  compAckQueue.io.enq.bits.owner := compAckId
  val isWriteAck = stateReg(compAckId).s_rcompack && !stateReg(compAckId).s_wcompack
  compAckQueue.io.enq.bits.write         := isWriteAck
  compAckQueue.io.enq.bits.flit.txnID    := Mux(isWriteAck, victimTxnReg(compAckId), rcompackTxnReg(compAckId))
  compAckQueue.io.enq.bits.flit.srcID    := 0.U
  compAckQueue.io.enq.bits.flit.tgtID    := Mux(isWriteAck, victimTgtReg(compAckId), rcompackTgtReg(compAckId))
  compAckQueue.io.enq.bits.flit.opcode   := DownstreamResponseOpcode.CompAck
  compAckQueue.io.enq.bits.flit.dbID     := 0.U
  compAckQueue.io.enq.bits.flit.respErr  := 0.U
  compAckQueue.io.enq.bits.flit.resp     := 0.U
  compAckQueue.io.enq.bits.flit.fwdState := 0.U
  compAckQueue.io.enq.bits.flit.pCrdType := 0.U
  compAckQueue.io.enq.bits.flit.qos      := 0.U
  compAckQueue.io.enq.bits.flit.cBusy    := 0.U
  compAckQueue.io.enq.bits.flit.tagOp    := 0.U
  compAckQueue.io.enq.bits.flit.traceTag := Mux(isWriteAck, victimAckTraceReg(compAckId), readAckTraceReg(compAckId))
  when(io.chiTXRSP.fire) {
    when(compAckQueue.io.deq.bits.write) {
      stateReg(compAckQueue.io.deq.bits.owner).s_wcompack := true.B
    }.otherwise {
      stateReg(compAckQueue.io.deq.bits.owner).s_rcompack := true.B
    }
  }

  // Any nested operation that invalidates the saved client supersedes an
  // unsent reverse Snoop. An already queued Snoop still owes its response.
  val queuedSnoopOwner        = RegEnable(snoopQueue.io.enq.bits.snoopTxnID, snoopQueue.io.enq.fire)
  val relinquishedBeforeSnoop = VecInit(
    (0 until p.mshrCount).map(i =>
      io.nestedwb.valid && (nestedMatches(i) || nestedHitMatch(i)) &&
        (io.nestedwb.bits.cSetDirty && !io.nestedwb.bits.cRetainClient ||
          io.nestedwb.bits.bInvDirty || io.nestedwb.bits.bToInvalid) &&
        taskReg(i).channel === TaskChannel.Req && !stateReg(i).s_rsnoop &&
        !(snoopQueue.io.count =/= 0.U && queuedSnoopOwner === i.U)
    )
  )
  val snoopCandidates         = VecInit(
    (0 until p.mshrCount).map(i =>
      validReg(i) && (!stateReg(i).s_rsnoop || !stateReg(i).s_psnoop) && !relinquishedBeforeSnoop(i)
    )
  )
  val snoopValid              = snoopCandidates.asUInt.orR
  val snoopId                 = PriorityEncoder(snoopCandidates)
  val invalidatingSnoop       = aliasMismatchReg(snoopId) ||
    (!dirReg(snoopId).hit && stateReg(snoopId).w_replResp) ||
    taskReg(snoopId).channel === TaskChannel.Req &&
    (taskReg(snoopId).opcode === InternalOpcode.ReadUnique ||
      taskReg(snoopId).opcode === InternalOpcode.MakeUnique ||
      taskReg(snoopId).opcode === InternalOpcode.CleanInvalid ||
      taskReg(snoopId).opcode === InternalOpcode.MakeInvalid)
  val snoopTag                = Mux(!dirReg(snoopId).hit && stateReg(snoopId).w_replResp, dirReg(snoopId).tag, taskReg(snoopId).tag)
  val snoopBlockedByResp      = io.upRespInfo
    .map(info =>
      info.valid &&
        info.bits.set === taskReg(snoopId).set && info.bits.tag === snoopTag
    )
    .reduce(_ || _)
  snoopQueue.io.enq.valid         := snoopValid && !snoopBlockedByResp && !pendingWbf(snoopId) && snoopQueue.io.count === 0.U
  snoopQueue.io.enq.bits.address  := CacheAddress.restore(
    snoopTag,
    taskReg(snoopId).set,
    io.sliceId,
    0.U(p.lineOffsetBits.W),
  )
  // The Snoop targets the directory's old client, not the triggering request's alias.
  snoopQueue.io.enq.bits.tagAlias := dirReg(snoopId).meta.alias
  val discardTarget = taskReg(snoopId).channel === TaskChannel.Req && dirReg(snoopId).hit &&
    (taskReg(snoopId).opcode === InternalOpcode.MakeUnique || taskReg(snoopId).opcode === InternalOpcode.MakeInvalid)
  val requestSnoop  = Mux(
    discardTarget,
    CompactCHIOpcode.Snp.SnpMakeInvalid,
    Mux(invalidatingSnoop, CompactCHIOpcode.Snp.SnpToInvalid, CompactCHIOpcode.Snp.SnpToShared),
  )
  snoopQueue.io.enq.bits.chiOpcode  := Mux(
    taskReg(snoopId).channel === TaskChannel.Snp,
    DownstreamSnoopTable.reverseSnoop(taskReg(snoopId).chiOpcode, dirReg(snoopId).meta.state),
    requestSnoop,
  )
  snoopQueue.io.enq.bits.targetID   := dirReg(snoopId).meta.clientID
  when(snoopQueue.io.enq.fire) {
    // Only the selected old client must be live; other ways may be unowned.
    assert(
      validReg(snoopId) && stateReg(snoopId).w_replResp &&
        dirReg(snoopId).meta.client && dirReg(snoopId).meta.state =/= CacheState.I,
      p"reverse Snoop has no live saved client snapshot slice=${io.sliceId} mshr=${snoopId} " +
        p"repl=${stateReg(snoopId).w_replResp} client=${dirReg(snoopId).meta.client} state=${dirReg(snoopId).meta.state.asUInt}",
    )
  }
  snoopQueue.io.enq.bits.snoopTxnID := snoopId
  snoopQueue.io.enq.bits.traceTag   := Mux(
    taskReg(snoopId).channel === TaskChannel.Snp,
    taskReg(snoopId).traceTag,
    taskReg(snoopId).upstreamTraceTag,
  )
  when(io.cchiSnoopTask.fire) {
    val firedId = io.cchiSnoopTask.bits.snoopTxnID(p.mshrBits - 1, 0)
    when(taskReg(firedId).channel === TaskChannel.Snp) {
      stateReg(firedId).s_psnoop := true.B
    }.otherwise {
      stateReg(firedId).s_rsnoop := true.B
    }
  }

  when(io.snoopAllocation.valid) {
    assert(validReg(io.snoopAllocation.bits.owner), "Snoop allocation has no MSHR owner")
    snoopDataIdReg(io.snoopAllocation.bits.owner) := io.snoopAllocation.bits.dataId
  }
  val snpRespInRange   = io.snpResp.bits.txnID < p.mshrCount.U
  val snpRespId        = io.snpResp.bits.txnID(p.mshrBits - 1, 0)
  when(io.snpResp.valid && snpRespInRange && validReg(snpRespId)) {
    dirReg(snpRespId).meta.client      := io.snpResp.bits.resp(1, 0) =/= 0.U
    dirReg(snpRespId).meta.clientState := io.snpResp.bits.resp(1, 0)
    when(
      victimPendingReg(snpRespId) && !victimDataReadyReg(snpRespId) &&
        io.snpResp.bits.respErr =/= CompactCHIRespErr.NDERR &&
        (dirReg(snpRespId).meta.state === CacheState.UD || !InternalOpcode.isCmo(taskReg(snpRespId).opcode))
    ) {
      captureVictimReg(snpRespId) := true.B
    }
    when(io.snpResp.bits.respErr === CompactCHIRespErr.NDERR) {
      when(!stateReg(snpRespId).s_txreq) {
        stateReg(snpRespId).s_txreq     := true.B
        stateReg(snpRespId).s_reissue   := true.B
        stateReg(snpRespId).s_rcompack  := true.B
        stateReg(snpRespId).w_compfirst := true.B
        stateReg(snpRespId).w_complast  := true.B
        stateReg(snpRespId).w_comp      := true.B
      }
      when(!stateReg(snpRespId).s_victimreq) {
        victimPendingReg(snpRespId)      := false.B
        stateReg(snpRespId).s_victimreq  := true.B
        stateReg(snpRespId).w_victimresp := true.B
        stateReg(snpRespId).s_cbwrdata   := true.B
      }
    }
    when(taskReg(snpRespId).channel === TaskChannel.Snp) {
      stateReg(snpRespId).w_psnoopackfirst := true.B
      stateReg(snpRespId).w_psnoopacklast  := true.B
    }.otherwise {
      stateReg(snpRespId).w_rsnoopackfirst := true.B
      stateReg(snpRespId).w_rsnoopacklast  := true.B
    }
  }
  val snpDataInRange   = io.snpDataResp.bits.txnID < p.mshrCount.U
  val snpDataId        = io.snpDataResp.bits.txnID(p.mshrBits - 1, 0)
  val snpDataBeatValid = io.snpDataResp.bits.dataID < p.beatCount.U
  val snpDataBeatMask  = UIntToOH(io.snpDataResp.bits.dataID, p.beatCount)
  when(io.snpDataResp.valid && snpDataInRange && snpDataBeatValid && validReg(snpDataId)) {
    val nextMask = snoopDataMaskReg(snpDataId) | snpDataBeatMask
    snoopDataMaskReg(snpDataId) := nextMask
    when(nextMask === Fill(p.beatCount, 1.U(1.W))) {
      dirReg(snpDataId).meta.client      := io.snpDataResp.bits.resp(1, 0) =/= 0.U
      dirReg(snpDataId).meta.clientState := io.snpDataResp.bits.resp(1, 0)
      dirReg(snpDataId).meta.dataErr     := corruptReg(snpDataId) ||
        io.snpDataResp.bits.respErr === CompactCHIRespErr.DERR || io.snpDataResp.bits.respErr === CompactCHIRespErr.NDERR
    }
    when(io.snpDataResp.bits.resp(2)) {
      dirReg(snpDataId).meta.state := CacheState.UD
      when(
        (InternalOpcode.isCmo(taskReg(snpDataId).opcode) || victimPendingReg(snpDataId)) &&
          (!victimPendingReg(snpDataId) || !stateReg(snpDataId).s_victimreq)
      ) {
        victimPendingReg(snpDataId)      := true.B
        stateReg(snpDataId).s_victimreq  := false.B
        stateReg(snpDataId).w_victimresp := false.B
        stateReg(snpDataId).s_cbwrdata   := false.B
      }
    }
    when(taskReg(snpDataId).channel === TaskChannel.Snp) {
      stateReg(snpDataId).w_psnoopackfirst := true.B
      when(nextMask === Fill(p.beatCount, 1.U(1.W))) {
        stateReg(snpDataId).w_psnoopacklast := true.B
      }
    }.otherwise {
      stateReg(snpDataId).w_rsnoopackfirst := true.B
      when(nextMask === Fill(p.beatCount, 1.U(1.W))) {
        stateReg(snpDataId).w_rsnoopacklast := true.B
      }
    }
  }
  assert(
    !(io.snpResp.valid && snpRespInRange && !validReg(snpRespId)),
    "upstream Snoop response targets an unallocated MSHR",
  )
  assert(
    !(io.snpDataResp.valid && snpDataInRange && !validReg(snpDataId)),
    "upstream Snoop data targets an unallocated MSHR",
  )

  val replId = io.replResp.bits.mshrId
  when(io.replResp.valid && validReg(replId)) {
    replProbeSentReg(replId) := false.B
  }
  when(io.replResp.valid && io.replResp.bits.retry && validReg(replId) && !deniedReg(replId)) {
    stateReg(replId).s_refill   := false.B
    stateReg(replId).s_retry    := false.B
    stateReg(replId).w_replResp := false.B
    replayDoneReg(replId)       := false.B
    val remaining = retryWaysReg(replId) & ~UIntToOH(io.replResp.bits.way, p.ways)
    retryWaysReg(replId) := Mux(remaining.orR, remaining, Fill(p.ways, 1.U(1.W)))
    when(retryCountReg(replId) === 2.U) {
      retryCountReg(replId) := 0.U
      backoffReg(replId)    := 20.U
      retryWaysReg(replId)  := Fill(p.ways, 1.U(1.W))
    }.otherwise(retryCountReg(replId) := retryCountReg(replId) + 1.U)
  }
  when(io.replResp.valid && !io.replResp.bits.retry && validReg(replId)) {
    stateReg(replId).w_replResp := true.B
    retryCountReg(replId)       := 0.U
    when(!deniedReg(replId) && !io.replResp.bits.error) {
      dirReg(replId).way  := io.replResp.bits.way
      dirReg(replId).tag  := io.replResp.bits.tag
      dirReg(replId).meta := io.replResp.bits.meta
    }
    // Only the first result for a replacement may arm its Victim. The replay
    // re-enters the Directory with the owner snapshot and returns the same
    // occupied meta; re-arming would restart the Victim request and clear an
    // already acknowledged reverse Snoop.
    when(
      !deniedReg(replId) && !io.replResp.bits.error && !dirReg(replId).hit &&
        io.replResp.bits.meta.state =/= CacheState.I &&
        !victimPendingReg(replId) && !victimCompleteReg(replId)
    ) {
      victimPendingReg(replId)      := true.B
      replayDoneReg(replId)         := false.B
      stateReg(replId).s_victimreq  := false.B
      // Clean Victim requests may complete with Comp or CompDBIDResp; dirty
      // Victim requests wait for CompDBIDResp before CopyBackWrData.
      stateReg(replId).w_victimresp := false.B
      when(io.replResp.bits.meta.client) {
        stateReg(replId).s_rsnoop         := false.B
        stateReg(replId).w_rsnoopackfirst := false.B
        stateReg(replId).w_rsnoopacklast  := false.B
        snoopDataMaskReg(replId)          := 0.U
      }
      when(io.replResp.bits.meta.state === CacheState.UD || !InternalOpcode.isCmo(taskReg(replId).opcode)) {
        stateReg(replId).s_cbwrdata := false.B
      }
    }
  }

  when(io.victimDataReady.valid) {
    victimDataReadyReg(io.victimDataReady.bits) := true.B
  }
  when(io.victimDataDone.valid) {
    victimCompleteReg(io.victimDataDone.bits) := true.B
    victimPendingReg(io.victimDataDone.bits)  := false.B
    when(!InternalOpcode.isCmo(taskReg(io.victimDataDone.bits).opcode)) {
      stateReg(io.victimDataDone.bits).s_refill := false.B
      replayDoneReg(io.victimDataDone.bits)     := false.B
    }
  }

  when(io.victimInvalidateDone.valid) {
    val id = io.victimInvalidateDone.bits
    assert(
      validReg(id) && victimInvalidatePendingReg(id) && victimInvalidateSentReg(id),
      "Victim directory cleanup completed without an owner",
    )
    victimInvalidatePendingReg(id) := false.B
    victimInvalidateSentReg(id)    := false.B
    dirReg(id).meta.state          := CacheState.I
    dirReg(id).meta.client         := false.B
    dirReg(id).meta.clientState    := 0.U
  }

  val victimCandidates      = VecInit(
    (0 until p.mshrCount).map(i =>
      validReg(i) && victimPendingReg(i) && !pendingWbf(i) && !io.nestedSnoopPending(i) && !stateReg(i).s_victimreq &&
        stateReg(i).w_rsnoopacklast &&
        (reissueArmedReg(i) && retryVictimReg(i) ||
          InternalOpcode.isCmo(taskReg(i).opcode) &&
          (dirReg(i).meta.state === CacheState.SC || dirReg(i).meta.state === CacheState.UC) ||
          victimDataReadyReg(i)) &&
        stateReg(i).s_rcompack
    )
  )
  val victimFirstCandidates = VecInit((0 until p.mshrCount).map(i => victimCandidates(i) && !reissueArmedReg(i)))
  val victimFirstValid      = victimFirstCandidates.asUInt.orR
  val victimFirstId         = PriorityEncoder(victimFirstCandidates)
  val victimRetryCandidates = VecInit(
    (0 until p.mshrCount).map(i => victimCandidates(i) && reissueArmedReg(i) && retryVictimReg(i))
  )
  val victimValid           = victimRetryCandidates.asUInt.orR
  val victimId              = PriorityEncoder(victimRetryCandidates)
  val txReqCandidates       = VecInit((0 until p.mshrCount).map { i =>
    val cmoDirtyBlocked = !deniedReg(i) && InternalOpcode.isCmo(taskReg(i).opcode) &&
      victimPendingReg(i) && !victimCompleteReg(i)
    // MSHR doc 4.2: the downstream CMO request waits for the nested
    // reverse Snoop to be acknowledged.
    val cmoSnoopBlocked = InternalOpcode.isCmo(taskReg(i).opcode) &&
      (!stateReg(i).w_rsnoopacklast || !stateReg(i).s_cmometaw)
    val needsPermission = (taskReg(i).opcode === InternalOpcode.ReadUnique ||
      taskReg(i).opcode === InternalOpcode.MakeUnique) &&
      dirReg(i).meta.state === CacheState.SC
    validReg(i) && taskReg(i).channel =/= TaskChannel.Snp && !cmoDirtyBlocked &&
    !cmoSnoopBlocked && !stateReg(i).s_txreq && (!dirReg(i).hit || needsPermission ||
      InternalOpcode.isCmo(taskReg(i).opcode))
  })
  val txReqValid            = txReqCandidates.asUInt.orR
  val requestId             = PriorityEncoder(txReqCandidates)
  val txReqId               = Mux(victimValid, victimId, requestId)
  val txReqTask             = Wire(new TaskBundle(p))
  txReqTask            := taskReg(txReqId)
  txReqTask.mshrTask   := true.B
  txReqTask.mshrId     := txReqId
  txReqTask.txnID      := txReqId
  txReqTask.size       := p.lineOffsetBits.U
  txReqTask.off        := 0.U
  when(victimValid) {
    txReqTask.tag          := dirReg(victimId).tag
    txReqTask.way          := dirReg(victimId).way
    txReqTask.likelyShared := victimLikelySharedReg(victimId)
    txReqTask.allowRetry   := false.B
    txReqTask.pCrdType     := retryPCrdReg(victimId)
    txReqTask.chiOpcode    := victimOpcodeReg(victimId)
  }.otherwise {
    val firstTxReqOpcode = MuxLookup(taskReg(requestId).opcode, DownstreamOpcode.ReadNotSharedDirty)(
      Seq(
        InternalOpcode.ReadUnique   -> DownstreamOpcode.ReadUnique,
        InternalOpcode.StashUnique  -> DownstreamOpcode.ReadUnique,
        InternalOpcode.MakeUnique   -> DownstreamOpcode.MakeUnique,
        // SPEC: IHI0050E.b §13.10.17, Table 13-12: CMO = 0x08/0x09/0x0a.
        InternalOpcode.CleanShared  -> chi.Opcode.CleanShared,
        InternalOpcode.CleanInvalid -> chi.Opcode.CleanInvalid,
        InternalOpcode.MakeInvalid  -> chi.Opcode.MakeInvalid,
      )
    )
    txReqTask.chiOpcode := Mux(reissueArmedReg(requestId), txReqOpcodeReg(requestId), firstTxReqOpcode)
    txReqTask.allowRetry := !reissueArmedReg(requestId)
    txReqTask.pCrdType   := Mux(reissueArmedReg(requestId), retryPCrdReg(requestId), 0.U)
  }
  txReqTask.expCompAck := DownstreamChiRequest.needsCompAck(txReqTask.chiOpcode)
  txReqTask.memAttr    := Cat(
    Mux(
      victimValid,
      txReqTask.chiOpcode =/= DownstreamOpcode.Evict && !InternalOpcode.isCmo(taskReg(victimId).opcode),
      true.B,
    ),
    true.B,
    false.B,
    true.B,
  )

  // A first Victim request is a MainPipe task; only credit-authorized reissues
  // bypass MainPipe through the direct MSHR TXREQ entrance.
  val victimRequest = Wire(new TaskBundle(p))
  victimRequest                      := taskReg(victimFirstId)
  victimRequest.mshrTask             := true.B
  victimRequest.pftResp              := false.B
  victimRequest.prefetchMergedDemand := false.B
  victimRequest.mshrId               := victimFirstId
  victimRequest.txnID                := victimFirstId
  victimRequest.tag                  := dirReg(victimFirstId).tag
  victimRequest.way                  := dirReg(victimFirstId).way
  victimRequest.size                 := p.lineOffsetBits.U
  victimRequest.off                  := 0.U
  victimRequest.useMetaSnapshot      := true.B
  victimRequest.meta                 := dirReg(victimFirstId).meta.asUInt.asTypeOf(new MetaSnapshot(p))
  victimRequest.dirHit               := dirReg(victimFirstId).hit
  victimRequest.refill               := false.B
  victimRequest.replaceData          := false.B
  victimRequest.sendVictimReq        := true.B
  // Use the reserved Victim snapshot; scheduling and response obligations stay here.
  val firstVictimOpcode = VictimWriteback.opcode(dirReg(victimFirstId).meta.state, taskReg(victimFirstId).opcode)
  val firstWriteEvict   = firstVictimOpcode === DownstreamOpcode.WriteEvictOrEvict
  victimRequest.expCompAck   := DownstreamChiRequest.needsCompAck(firstVictimOpcode)
  victimRequest.likelyShared := firstWriteEvict && dirReg(victimFirstId).meta.state === CacheState.SC
  victimRequest.allowRetry   := true.B
  victimRequest.pCrdType     := 0.U
  victimRequest.chiOpcode    := firstVictimOpcode
  victimRequest.memAttr      := Cat(!InternalOpcode.isCmo(taskReg(victimFirstId).opcode), true.B, false.B, true.B)
  victimRequest.txTarget     := (1 << TxTarget.ChiReq).U

  txReqQueue.io.enq.valid := (victimValid || txReqValid) && txReqQueue.io.count === 0.U
  txReqQueue.io.enq.bits  := txReqTask
  when(io.chiTXREQTask.fire) {
    val firedId  = io.chiTXREQTask.bits.mshrId
    val isVictim = DownstreamChiRequest.isVictim(io.chiTXREQTask.bits.chiOpcode)
    when(isVictim) {
      stateReg(firedId).s_victimreq := true.B
      stateReg(firedId).s_reissue   := true.B
      victimOpcodeReg(firedId)      := io.chiTXREQTask.bits.chiOpcode
      reissueArmedReg(firedId)      := false.B
    }.otherwise {
      txReqOpcodeReg(firedId)     := io.chiTXREQTask.bits.chiOpcode
      stateReg(firedId).s_txreq   := true.B
      stateReg(firedId).s_reissue := true.B
      reissueArmedReg(firedId)    := false.B
    }
  }

  val copyCandidates = VecInit(
    (0 until p.mshrCount).map(i =>
      validReg(i) && victimPendingReg(i) && !pendingWbf(i) && !victimDataReadyReg(i) && !copySnoopSentReg(i) &&
        (snoopDataMaskReg(i) === Fill(p.beatCount, 1.U(1.W)) || captureVictimReg(i))
    )
  )
  val copyValid      = copyCandidates.asUInt.orR
  val copyId         = PriorityEncoder(copyCandidates)
  val copyTask       = Wire(new TaskBundle(p))
  copyTask                      := taskReg(copyId)
  copyTask.mshrTask             := true.B
  copyTask.pftResp              := false.B
  copyTask.prefetchMergedDemand := false.B
  copyTask.mshrId               := copyId
  copyTask.copySnoopData        := !captureVictimReg(copyId)
  copyTask.captureVictim        := captureVictimReg(copyId)
  copyTask.refill               := false.B
  copyTask.replaceData          := !captureVictimReg(copyId)
  copyTask.tag                  := dirReg(copyId).tag
  copyTask.way                  := dirReg(copyId).way
  copyTask.writeBackId          := snoopDataIdReg(copyId)
  copyTask.denied               := deniedReg(copyId)
  copyTask.corrupt              := corruptReg(copyId)
  copyTask.txTarget             := 0.U

  val victimDataCandidates = VecInit(
    (0 until p.mshrCount).map(i =>
      validReg(i) && !pendingWbf(i) && !io.nestedSnoopPending(i) && stateReg(i).w_victimresp && !stateReg(i).s_cbwrdata
    )
  )
  val victimDataValid      = victimDataCandidates.asUInt.orR
  val victimDataId         = PriorityEncoder(victimDataCandidates)
  val victimDataTask       = Wire(new TaskBundle(p))
  victimDataTask                      := taskReg(victimDataId)
  victimDataTask.mshrTask             := true.B
  victimDataTask.pftResp              := false.B
  victimDataTask.prefetchMergedDemand := false.B
  victimDataTask.mshrId               := victimDataId
  victimDataTask.tag                  := dirReg(victimDataId).tag
  victimDataTask.way                  := dirReg(victimDataId).way
  victimDataTask.refill               := false.B
  victimDataTask.replaceData          := true.B
  victimDataTask.sendVictimData       := true.B
  victimDataTask.useMetaSnapshot      := true.B
  victimDataTask.meta                 := dirReg(victimDataId).meta.asUInt.asTypeOf(new MetaSnapshot(p))
  victimDataTask.dirHit               := dirReg(victimDataId).hit
  victimDataTask.chiOpcode            := DownstreamDataOpcode.CopyBackWrData
  victimDataTask.traceTag             := copybackTraceReg(victimDataId)
  victimDataTask.tgtID                := victimTgtReg(victimDataId)
  victimDataTask.txnID                := victimTxnReg(victimDataId)
  victimDataTask.dbID                 := 0.U
  // The target request owns the denied/replay result.  The victim writeback
  // remains a separate completion: a failed WriteBackFull still transfers the
  // captured line before the old directory entry is deallocated.
  victimDataTask.denied               := false.B
  victimDataTask.corrupt              := corruptReg(victimDataId) || dirReg(victimDataId).meta.dataErr
  victimDataTask.resp                 := Mux(
    dirReg(victimDataId).meta.state === CacheState.UD,
    CompactCHIResp.UC_PD,
    dirReg(victimDataId).meta.state.asUInt,
  )
  victimDataTask.txTarget             := (1 << TxTarget.ChiDat).U

  // Wait for MainPipe to transfer the full payload into a stable TXDAT queue.
  // Keep the Victim's way/address reserved until the metadata write is acknowledged.
  val victimInvalidateCandidates = VecInit(
    (0 until p.mshrCount).map(i =>
      validReg(i) && victimInvalidatePendingReg(i) && !victimInvalidateSentReg(i) &&
        victimCompleteReg(i) && !victimPendingReg(i) && !pendingWbf(i) && !io.nestedSnoopPending(i)
    )
  )
  val victimInvalidateValid      = victimInvalidateCandidates.asUInt.orR
  val victimInvalidateId         = PriorityEncoder(victimInvalidateCandidates)
  val victimInvalidateTask       = Wire(new TaskBundle(p))
  victimInvalidateTask                  := 0.U.asTypeOf(new TaskBundle(p))
  victimInvalidateTask.channel          := TaskChannel.Req
  victimInvalidateTask.mshrTask         := true.B
  victimInvalidateTask.mshrId           := victimInvalidateId
  victimInvalidateTask.invalidateVictim := true.B
  victimInvalidateTask.tag              := dirReg(victimInvalidateId).tag
  victimInvalidateTask.set              := taskReg(victimInvalidateId).set
  victimInvalidateTask.way              := dirReg(victimInvalidateId).way
  victimInvalidateTask.useMetaSnapshot  := true.B
  victimInvalidateTask.meta             := dirReg(victimInvalidateId).meta.asUInt.asTypeOf(new MetaSnapshot(p))
  victimInvalidateTask.dirHit           := true.B

  val replProbeCandidates = VecInit((0 until p.mshrCount).map { i =>
    validReg(i) && !replProbeSentReg(i) && !deniedReg(i) && !taskReg(i).fromL2pft && !mergeReg(i) &&
    (taskReg(i).opcode === InternalOpcode.ReadShared || taskReg(i).opcode === InternalOpcode.ReadUnique) &&
    !stateReg(i).w_replResp && backoffReg(i) === 0.U
  })
  val replProbeValid      = replProbeCandidates.asUInt.orR
  val replProbeId         = PriorityEncoder(replProbeCandidates)
  val replProbeTask       = Wire(new TaskBundle(p))
  replProbeTask                      := taskReg(replProbeId)
  replProbeTask.mshrTask             := true.B
  replProbeTask.pftResp              := false.B
  replProbeTask.prefetchMergedDemand := false.B
  replProbeTask.mshrId               := replProbeId
  replProbeTask.refill               := true.B
  replProbeTask.replProbe            := true.B
  replProbeTask.useMetaSnapshot      := false.B
  replProbeTask.dirHit               := false.B
  replProbeTask.txTarget             := 0.U

  // The critical beat does not wait for the Victim writeback: it needs the
  // reverse Snoop acknowledged, not the victim way released.
  val earlyCandidates = VecInit((0 until p.mshrCount).map { i =>
    val criticalMask    = UIntToOH(taskReg(i).off(5), p.beatCount)
    val writableDemand  =
      p.writableRequesters.toSeq.sorted.map(id => taskReg(i).srcID === id.U).foldLeft(false.B)(_ || _)
    val awaitCleanGrant = taskReg(i).opcode === InternalOpcode.ReadShared && !dirReg(i).hit &&
      writableDemand && cleanUniqueDataReg(i) && !refillDirtyReg(i) && !corruptReg(i)
    validReg(i) && !earlySentReg(i) && !pendingWbf(i) && !io.nestedSnoopPending(i) &&
    InternalOpcode.isRead(taskReg(i).opcode) && !awaitCleanGrant &&
    !CompactChiTransaction.readUniqueWithoutData(taskReg(i), dirReg(i), p) &&
    !deniedReg(i) && stateReg(i).w_comp &&
    stateReg(i).w_replResp && stateReg(i).w_rsnoopacklast && !stateReg(i).s_refill &&
    (dataMaskReg(i) & criticalMask).orR && dataMaskReg(i) =/= Fill(p.beatCount, 1.U(1.W))
  })
  val earlyValid      = earlyCandidates.asUInt.orR
  val earlyId         = PriorityEncoder(earlyCandidates)
  val earlyTask       = Wire(new TaskBundle(p))
  earlyTask                      := taskReg(earlyId)
  earlyTask.mshrTask             := true.B
  earlyTask.pftResp              := false.B
  earlyTask.prefetchMergedDemand := false.B
  earlyTask.mshrId               := earlyId
  earlyTask.way                  := dirReg(earlyId).way
  earlyTask.useMetaSnapshot      := true.B
  earlyTask.meta                 := dirReg(earlyId).meta.asUInt.asTypeOf(new MetaSnapshot(p))
  earlyTask.dirHit               := dirReg(earlyId).hit
  earlyTask.refill               := true.B
  earlyTask.earlyRefill          := true.B
  earlyTask.partialData          := true.B
  earlyTask.beatMask             := UIntToOH(taskReg(earlyId).off(5), p.beatCount)
  earlyTask.refillDirty          := refillDirtyReg(earlyId)
  earlyTask.txTarget             := (1 << TxTarget.CchiDat).U

  val replayTask        = Wire(new TaskBundle(p))
  // Replay waits for all required downstream data and reverse-Snoop responses.
  val replayEligibility = (0 until p.mshrCount).map { i =>
    val txClass          = CompactChiTransaction.classify(taskReg(i), dirReg(i))
    val replayPending    =
      Mux(txClass.isSnoop, !stateReg(i).s_snpresp, Mux(txClass.isCmo, !stateReg(i).s_cmoresp, !stateReg(i).s_refill))
    val responseReady    = Mux(
      txClass.isSnoop,
      stateReg(i).w_psnoopacklast,
      // CompData supplies completion state with the first beat, while the last
      // beat and reverse-Snoop response protect data readiness.
      stateReg(i).w_complast && stateReg(i).w_comp && stateReg(i).w_rsnoopacklast &&
        (!txClass.isCmo || stateReg(i).w_victimresp && stateReg(i).s_cbwrdata && !victimPendingReg(i)) &&
        (taskReg(i).opcode =/= InternalOpcode.MakeUnique || !victimPendingReg(i)),
    )
    // Once a Victim request has issued, the replay must see its completion.
    // A stale replay firing with victimDataDone would overwrite its s_refill
    // clear, then stall in MainPipe with victimComplete still false.
    val waitingForVictim = !txClass.isSnoop && !txClass.isCmo &&
      victimPendingReg(i) && stateReg(i).s_victimreq
    val otherwiseReady   = validReg(i) && !victimInvalidatePendingReg(i) && !pendingWbf(i) &&
      backoffReg(i) === 0.U && replayPending && responseReady
    val victimBlocked    = otherwiseReady && waitingForVictim && dataMaskReg(i).andR && !deniedReg(i)
    (otherwiseReady && !waitingForVictim, victimBlocked)
  }
  val replayCandidates  = VecInit(replayEligibility.map(_._1))
  io.victimBlockedRefills.foreach(_ := PopCount(replayEligibility.map(_._2)))
  val replayValid       = replayCandidates.asUInt.orR
  val replayId          = PriorityEncoder(replayCandidates)
  val replayHasWay      = stateReg(replayId).w_replResp || dirReg(replayId).hit
  replayTask                 := taskReg(replayId)
  replayTask.mshrTask        := true.B
  replayTask.mshrId          := replayId
  replayTask.way             := dirReg(replayId).way
  replayTask.useMetaSnapshot := true.B
  replayTask.meta            := dirReg(replayId).meta.asUInt.asTypeOf(new MetaSnapshot(p))
  replayTask.dirHit          := dirReg(replayId).hit
  val replayClass = CompactChiTransaction.classify(taskReg(replayId), dirReg(replayId))
  replayTask.refill            := stateReg(replayId).w_comp && !deniedReg(replayId) &&
    !replayClass.isCmo &&
    (!dirReg(replayId).hit || dataMaskReg(replayId) === Fill(p.beatCount, 1.U(1.W)))
  replayTask.refillDirty       := refillDirtyReg(replayId)
  replayTask.stashRefillUnique := p.writableRequesters.nonEmpty.B &&
    taskReg(replayId).opcode === InternalOpcode.StashShared &&
    dataMaskReg(replayId).andR && cleanUniqueDataReg(replayId)
  val writableRefillRequester = p.writableRequesters.toSeq.sorted
    .map(id => taskReg(replayId).srcID === id.U)
    .foldLeft(false.B)(_ || _)
  // A critical beat already dispatched as SC fixes the capability for the whole response.
  replayTask.readSharedRefillUnique := replayTask.refill &&
    taskReg(replayId).opcode === InternalOpcode.ReadShared && !dirReg(replayId).hit &&
    writableRefillRequester && !earlySentReg(replayId) && dataMaskReg(replayId).andR &&
    cleanUniqueDataReg(replayId) && !refillDirtyReg(replayId) && !corruptReg(replayId)
  replayTask.earlyRefill            := false.B
  replayTask.partialData            := false.B
  replayTask.beatMask               := Mux(
    earlySentReg(replayId),
    Fill(p.beatCount, 1.U(1.W)) & ~UIntToOH(taskReg(replayId).off(5), p.beatCount),
    Fill(p.beatCount, 1.U(1.W)),
  )
  // A miss can also own freshly recalled Victim bytes in its low WBB slot.
  // Keep that source after the high receive slot's mask is retired.
  replayTask.replaceData            := snoopDataMaskReg(replayId) === Fill(p.beatCount, 1.U(1.W)) ||
    victimDataReadyReg(replayId)
  replayTask.writeBackId            := Mux(
    victimDataReadyReg(replayId) &&
      snoopDataMaskReg(replayId) =/= Fill(p.beatCount, 1.U(1.W)),
    replayId,
    snoopDataIdReg(replayId),
  )
  replayTask.victimComplete         := victimCompleteReg(replayId)
  replayTask.denied                 := deniedReg(replayId)
  replayTask.corrupt                := corruptReg(replayId)
  replayTask.wayMask                := retryWaysReg(replayId)
  // The completed probe already reserved this empty way through blockRefill.
  // Installation uses the same snapshot that Directory would return for the owner.
  replayTask.refillUseReservedWay   := replayTask.refill &&
    (replayTask.opcode === InternalOpcode.ReadShared || replayTask.opcode === InternalOpcode.ReadUnique) &&
    !dirReg(replayId).hit && stateReg(replayId).w_replResp &&
    dirReg(replayId).meta.state === CacheState.I && !dirReg(replayId).meta.client &&
    !victimPendingReg(replayId) && !io.nestedSnoopPending(replayId) &&
    !replayTask.replaceData && !replayTask.corrupt && !mergeReg(replayId)
  val metaCandidates = VecInit((0 until p.mshrCount).map(i => validReg(i) && !stateReg(i).s_cmometaw))
  val metaValid      = metaCandidates.asUInt.orR
  val metaId         = PriorityEncoder(metaCandidates)
  val metaTask       = Wire(new TaskBundle(p))
  metaTask                      := taskReg(metaId)
  metaTask.mshrTask             := true.B
  metaTask.pftResp              := false.B
  metaTask.prefetchMergedDemand := false.B
  metaTask.mshrId               := metaId
  metaTask.cmoMetaOnly          := true.B
  metaTask.useMetaSnapshot      := true.B
  metaTask.meta                 := dirReg(metaId).meta.asUInt.asTypeOf(new MetaSnapshot(p))
  metaTask.dirHit               := dirReg(metaId).hit
  metaTask.way                  := dirReg(metaId).way
  metaTask.txTarget             := 0.U
  replayQueue.io.enq.valid      := (copyValid || victimFirstValid || victimDataValid || victimInvalidateValid || replProbeValid || earlyValid || replayValid || metaValid) &&
    replayQueue.io.count === 0.U
  replayQueue.io.enq.bits       := Mux(
    copyValid,
    copyTask,
    Mux(
      victimFirstValid,
      victimRequest,
      Mux(
        victimDataValid,
        victimDataTask,
        Mux(
          victimInvalidateValid,
          victimInvalidateTask,
          Mux(
            earlyValid,
            earlyTask,
            Mux(
              replayValid && (replayHasWay || !replProbeValid),
              replayTask,
              Mux(replProbeValid, replProbeTask, metaTask),
            ),
          ),
        ),
      ),
    ),
  )
  when(io.mshrTask.fire) {
    val firedTask = io.mshrTask.bits
    val firedId   = firedTask.mshrId
    when(firedTask.replaceData) {
      // replaceData can name a complete high receive slot before it is copied,
      // or the MSHR's low WBB slot after capture. Victim TXDAT uses only low.
      val receiveComplete = snoopDataMaskReg(firedId) === Fill(p.beatCount, 1.U(1.W))
      assert(
        validReg(firedId) && (victimDataReadyReg(firedId) ||
          !firedTask.sendVictimData && receiveComplete),
        "buffered task has no complete live owner data",
      )
    }
    when(firedTask.prefetchMergedDemand)(taskReg(firedId).prefetchMergedDemand := false.B)
    when(firedTask.sendVictimReq) {
      stateReg(firedId).s_victimreq  := true.B
      stateReg(firedId).s_reissue    := true.B
      victimOpcodeReg(firedId)       := firedTask.chiOpcode
      victimLikelySharedReg(firedId) := firedTask.likelyShared
    }.elsewhen(firedTask.invalidateVictim) {
      victimInvalidateSentReg(firedId) := true.B
    }.elsewhen(firedTask.replProbe) {
      replProbeSentReg(firedId) := true.B
    }.elsewhen(firedTask.earlyRefill) {
      earlySentReg(firedId) := true.B
    }.elsewhen(firedTask.cmoMetaOnly) {
      stateReg(firedId).s_cmometaw := true.B
    }.elsewhen(firedTask.copySnoopData || firedTask.captureVictim) {
      copySnoopSentReg(firedId) := true.B
    }.elsewhen(firedTask.sendVictimData) {
      stateReg(firedId).s_cbwrdata := true.B
    }.otherwise {
      when(firedTask.channel === TaskChannel.Snp) {
        stateReg(firedId).s_snpresp := true.B
        when(DownstreamSnoopTable.isFwded(firedTask.chiOpcode)) {
          stateReg(firedId).s_dct := true.B
        }
      }.elsewhen(InternalOpcode.isCmo(firedTask.opcode)) {
        stateReg(firedId).s_cmoresp  := true.B
        stateReg(firedId).s_cmometaw := true.B
      }.otherwise {
        stateReg(firedId).s_refill := true.B
        stateReg(firedId).s_retry  := true.B
      }
    }
  }

  for (i <- 0 until p.mshrCount) {
    when(io.nestedwb.valid && (nestedMatches(i) || nestedHitMatch(i)) && relinquishedBeforeSnoop(i)) {
      stateReg(i).s_rsnoop         := true.B
      stateReg(i).w_rsnoopackfirst := true.B
      stateReg(i).w_rsnoopacklast  := true.B
    }
    when(io.nestedwb.valid && nestedMatches(i)) {
      when(io.nestedwb.bits.cSetDirty) {
        dirReg(i).meta.state   := CacheState.UD
        when(!io.nestedwb.bits.cRetainClient)(dirReg(i).meta.client := false.B)
        when(relinquishedBeforeSnoop(i)) {
          stateReg(i).s_rsnoop         := true.B
          stateReg(i).w_rsnoopackfirst := true.B
          stateReg(i).w_rsnoopacklast  := true.B
        }
        victimDataReadyReg(i)  := true.B
        dirReg(i).meta.dataErr := io.nestedwb.bits.corrupt
        when(
          InternalOpcode.isCmo(taskReg(i).opcode) && taskReg(i).opcode =/= InternalOpcode.MakeInvalid &&
            !victimCompleteReg(i) && !victimPendingReg(i)
        ) {
          victimPendingReg(i)      := true.B
          stateReg(i).s_victimreq  := false.B
          stateReg(i).w_victimresp := false.B
          stateReg(i).s_cbwrdata   := false.B
        }
        when(!dirReg(i).hit)(snoopDataMaskReg(i)                    := 0.U)
      }
      when(io.nestedwb.bits.bInvDirty && taskReg(i).channel === TaskChannel.Req) {
        dirReg(i).meta.state  := CacheState.I
        dirReg(i).meta.client := false.B
        val victimExposed = io.chiTXREQTask.valid && io.chiTXREQTask.bits.mshrId === i.U &&
          DownstreamChiRequest.isVictim(io.chiTXREQTask.bits.chiOpcode) ||
          replayQueue.io.deq.valid && replayQueue.io.deq.bits.sendVictimReq &&
          replayQueue.io.deq.bits.mshrId === i.U
        when(!stateReg(i).s_victimreq && !victimExposed) {
          victimPendingReg(i)      := false.B
          victimCompleteReg(i)     := true.B
          stateReg(i).s_victimreq  := true.B
          stateReg(i).w_victimresp := true.B
          stateReg(i).s_cbwrdata   := true.B
          stateReg(i).s_refill     := false.B
          replayDoneReg(i)         := false.B
        }
      }
    }
    val nestedHit = validReg(i) && dirReg(i).hit && taskReg(i).set === io.nestedwb.bits.set &&
      dirReg(i).tag === io.nestedwb.bits.tag && taskReg(i).channel === TaskChannel.Req
    when(io.nestedwb.valid && nestedHit) {
      when(io.nestedwb.bits.bToClean && dirReg(i).meta.state === CacheState.UD) {
        dirReg(i).meta.state := CacheState.UC
      }
      when(io.nestedwb.bits.bToShared)(dirReg(i).meta.state := CacheState.SC)
      when(io.nestedwb.bits.bToInvalid) {
        dirReg(i).meta.state   := CacheState.I
        dirReg(i).meta.client  := false.B
        dirReg(i).hit          := false.B
        aliasMismatchReg(i)    := false.B
        stateReg(i).w_replResp := InternalOpcode.isCmo(taskReg(i).opcode) || deniedReg(i)
      }
    }
  }

  for (i <- 0 until p.mshrCount) {
    io.msInfo(i).valid            := validReg(i)
    io.msInfo(i).bits.valid       := validReg(i)
    io.msInfo(i).bits.set         := taskReg(i).set
    io.msInfo(i).bits.way         := dirReg(i).way
    io.msInfo(i).bits.tag         := taskReg(i).tag
    io.msInfo(i).bits.metaTag     := dirReg(i).tag
    io.msInfo(i).bits.meta        := dirReg(i).meta
    io.msInfo(i).bits.dirHit      := dirReg(i).hit
    io.msInfo(i).bits.blockRefill := !dirReg(i).hit && stateReg(i).w_replResp
    io.msInfo(i).bits.willFree    := retireNow(i)
    io.msInfo(i).bits.aliasTask   := aliasMismatchReg(i)
    io.msInfo(i).bits.isPrefetch  := taskReg(i).fromL2pft
    val owner      = taskReg(i)
    val usable     = owner.channel === TaskChannel.Req && !deniedReg(i) && !corruptReg(i)
    val uniqueLine = owner.fromL2pft && owner.opcode === InternalOpcode.StashUnique ||
      owner.opcode === InternalOpcode.ReadUnique && owner.expCompData
    io.msInfo(i).bits.coversUniqueHint    := usable && uniqueLine
    io.msInfo(i).bits.coversSharedHint    := usable && (uniqueLine || owner.opcode === InternalOpcode.ReadShared ||
      owner.fromL2pft && owner.opcode === InternalOpcode.StashShared)
    io.msInfo(i).bits.prefetchMerge       := mergeReg(i)
    // A complete prefetch may have handed its task to the replay queue.
    io.msInfo(i).bits.prefetchMergeClosed := stateReg(i).w_complast || stateReg(i).s_refill ||
      deniedReg(i) || corruptReg(i)
    io.msInfo(i).bits.wCompFirst          := stateReg(i).w_compfirst
    io.msInfo(i).bits.wVictimResp         := stateReg(i).w_victimresp
    io.msInfo(i).bits.wReplResp           := stateReg(i).w_replResp
    io.msInfo(i).bits.wSnoopAckLast       := Mux(
      taskReg(i).channel === TaskChannel.Snp,
      stateReg(i).w_psnoopacklast,
      stateReg(i).w_rsnoopacklast,
    )
    io.msInfo(i).bits.retryActive         := retryPendingReg(i) || reissueArmedReg(i) || retryReissueReg(i)
    io.msInfo(i).bits.sVictimReq          := stateReg(i).s_victimreq
    io.msInfo(i).bits.sCmoResp            := stateReg(i).s_cmoresp
    io.msInfo(i).bits.sCmoMetaW           := stateReg(i).s_cmometaw
    io.msInfo(i).bits.replaceData         := victimPendingReg(i) && victimDataReadyReg(i)
    io.msInfo(i).bits.victimToClean       := taskReg(i).opcode === InternalOpcode.CleanShared
  }

  // Independent channel errors are accumulated before allocation/retirement priority.
  for (i <- 0 until p.mshrCount) {
    val dataEvent          = rxDataMatch && rxDataBeatValid && rxId === i.U
    val responseEvent      = io.chiRXRSP.valid && rxRspInRange && validReg(i) && rxRspId === i.U
    val snoopResponseEvent = io.snpResp.valid && snpRespInRange && validReg(i) && snpRespId === i.U
    val snoopDataEvent     = io.snpDataResp.valid && snpDataInRange && snpDataBeatValid && validReg(i) && snpDataId === i.U
    val nestedDataEvent    = io.nestedwb.valid && nestedMatches(i) && io.nestedwb.bits.cSetDirty
    val replacementError   = io.replResp.valid && !io.replResp.bits.retry && replId === i.U &&
      validReg(i) && io.replResp.bits.error
    val deniedEvent        = dataEvent && io.chiRXDAT.bits.respErr === chi.RespErrEncodings.NDERR ||
      responseEvent && io.chiRXRSP.bits.respErr === chi.RespErrEncodings.NDERR ||
      snoopResponseEvent && io.snpResp.bits.respErr === CompactCHIRespErr.NDERR ||
      snoopDataEvent && io.snpDataResp.bits.respErr === CompactCHIRespErr.NDERR ||
      nestedDataEvent && io.nestedwb.bits.denied || replacementError
    // L2Slice asserts on DataCheck errors; this fold is the synthesis fallback, as CoupledL2.
    val dataCheckError     = dataEvent &&
      ChiDataIntegrity.checkError(io.chiRXDAT.bits.data, io.chiRXDAT.bits.dataCheck, d.dataCheckBits)
    val poisonError        = dataEvent && io.chiRXDAT.bits.poison.orR
    val corruptEvent       = dataEvent &&
      (io.chiRXDAT.bits.respErr === chi.RespErrEncodings.DERR || io.chiRXDAT.bits.respErr === chi.RespErrEncodings.NDERR ||
        dataCheckError || poisonError) ||
      responseEvent && io.chiRXRSP.bits.respErr === chi.RespErrEncodings.DERR ||
      snoopResponseEvent && io.snpResp.bits.respErr === CompactCHIRespErr.DERR ||
      snoopDataEvent &&
      (io.snpDataResp.bits.respErr === CompactCHIRespErr.DERR || io.snpDataResp.bits.respErr === CompactCHIRespErr.NDERR)
    val corruptBase        = Mux(nestedDataEvent, io.nestedwb.bits.corrupt, corruptReg(i))
    val allocating         = io.mshrAlloc_s3.valid && hasAvailable && allocPtr === i.U
    // Accumulate both receive channels together, including simultaneous responses.
    val upstreamTrace      = (snoopResponseEvent && io.snpResp.bits.traceTag) ||
      (snoopDataEvent && io.snpDataResp.bits.traceTag)
    when(upstreamTrace && !allocating && !retireNow(i)) {
      taskReg(i).traceTag := taskReg(i).traceTag || upstreamTrace
      val merging = io.aMergeTask.valid && io.aMergeTask.bits.id === i.U
      taskReg(i).upstreamTraceTag := Mux(
        merging,
        io.aMergeTask.bits.task.upstreamTraceTag,
        taskReg(i).upstreamTraceTag,
      ) || upstreamTrace
    }
    deniedReg(i) := Mux(
      allocating,
      allocTask.denied || allocDir.error,
      Mux(retireNow(i), false.B, deniedReg(i) || deniedEvent),
    )
    corruptReg(i) := Mux(allocating, allocTask.corrupt, Mux(retireNow(i), false.B, corruptBase || corruptEvent))
  }

  val validCount = PopCount(validReg)
  io.count           := validCount
  io.block           := 0.U.asTypeOf(new BlockInfo)
  io.block.blockREQ  := validCount >= (p.mshrCount - 1).U
  io.block.blockSNP  := validCount >= p.mshrCount.U
  io.block.blockMSHR := false.B
  assert(!(io.mshrAlloc_s3.valid && !hasAvailable), "MSHR allocation without capacity")
}
