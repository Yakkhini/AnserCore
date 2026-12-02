/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._

import anserl2.utils.{RoundRobinArbiter, StableArbiter}

import chisel3._
import chisel3.util._

/** One-outstanding Non-cacheable read/write bridge for the Compact CHI boundary. */
class MMIOBridgeEntry(c: CompactCHIParams, d: CHIParams, p: CacheParams, localIdBits: Int) extends Module {
  require(localIdBits > 0 && d.txnIdBits > localIdBits && c.dbidBits > localIdBits)
  require(
    c.dataBits == 256 && d.dataBits == 256 && p.beatCount == 2,
    "MMIOBridge implements two 256-bit beats per 64-byte line",
  )
  val io = IO(new Bundle {
    val entryId           = Input(UInt(localIdBits.W))
    val req               = Flipped(Decoupled(new CompactCHIReqFlit(c, p.wayBits)))
    val upDatIn           = Flipped(Decoupled(new CompactCHIUpDatFlit(c)))
    val upRsp             = Decoupled(new CompactCHIDownRspFlit(c))
    val upDat             = Decoupled(new CompactCHIDownDatFlit(c))
    val downReq           = Decoupled(new chi.CHIREQ(d))
    val downRsp           = Flipped(Decoupled(new chi.CHIRSP(d)))
    val downDat           = Flipped(Decoupled(new chi.CHIDAT(d)))
    val downTxDat         = Decoupled(new chi.CHIDAT(d))
    val l2NodeId          = Input(UInt(d.nodeIdBits.W))
    val homeNodeId        = Input(UInt(d.nodeIdBits.W))
    val busy              = Output(Bool())
    val waitOnReadReceipt = Output(Bool())
  })

  val Seq(
    sIdle,
    sWriteDBID,
    sCollectWrite,
    sSendReq,
    sWaitRead,
    sWaitWriteDBID,
    sSendWriteData,
    sWaitWriteComp,
    sSendWriteComp,
    sWaitCredit,
  )         = Enum(10)
  val state = RegInit(sIdle)
  io.busy := state =/= sIdle
  val reqReg            = RegInit(0.U.asTypeOf(new CompactCHIReqFlit(c, p.wayBits)))
  val requestSrc        = RegInit(0.U(d.nodeIdBits.W))
  val requestTgt        = RegInit(0.U(d.nodeIdBits.W))
  val retried           = RegInit(false.B)
  val retrySrc          = RegInit(0.U(d.nodeIdBits.W))
  val retryPCrdType     = RegInit(0.U(4.W))
  // SPEC: IHI0050E.b §14.2.1: previously issued credits guarantee acceptance.
  // Reserve both 256-bit packets of the AnserL2 64B read extension per entry,
  // independently of ReadReceipt, completion ordering and upstream readiness.
  val readDatQueue      = Module(new Queue(new chi.CHIDAT(d), p.beatCount, flow = false))
  val readDatValid      = readDatQueue.io.deq.valid
  val readDatReg        = readDatQueue.io.deq.bits
  val readCompletion    = RegInit(false.B)
  val readCompletionErr = RegInit(0.U(d.respErrBits.W))
  val readReceiptSeen   = RegInit(false.B)
  val needsReadReceipt  = RegInit(false.B)
  val readMask          = RegInit(0.U(p.beatCount.W))
  val writeData         = RegInit(VecInit(Seq.fill(p.beatCount)(0.U(c.dataBits.W))))
  val writeByteEn       = RegInit(VecInit(Seq.fill(p.beatCount)(0.U(c.byteEnableBits.W))))
  val writeMask         = RegInit(0.U(p.beatCount.W))
  val writeCompletion   = RegInit(false.B)
  val writeCompErr      = RegInit(0.U(d.respErrBits.W))
  val sendBeat          = RegInit(0.U(1.W))
  val writeTgt          = RegInit(0.U(d.nodeIdBits.W))
  val writeTxn          = RegInit(0.U(d.dbidBits.W))
  val writeTraceTag     = RegInit(false.B)
  val writeCompTraceTag = RegInit(false.B)
  val mmioDownTxn       = CompactCHIIdLayout.mmioEncoded(io.entryId, d.txnIdBits, localIdBits)
  val mmioUpDBID        = CompactCHIIdLayout.mmioEncoded(io.entryId, c.dbidBits, localIdBits)

  val isRead  = io.req.bits.opcode === CompactCHIOpcode.Req.ReadNoSnp
  val isWrite = io.req.bits.opcode === CompactCHIOpcode.Req.WriteNoSnpPtl ||
    io.req.bits.opcode === CompactCHIOpcode.Req.WriteNoSnpFull
  io.req.ready := state === sIdle && (isRead || isWrite)
  when(io.req.fire) {
    assert(io.req.bits.size <= 6.U, "MMIO request exceeds the cache-line size")
    assert(
      io.req.bits.opcode =/= CompactCHIOpcode.Req.WriteNoSnpFull || io.req.bits.size === 6.U,
      "WriteNoSnpFull must cover a complete cache line",
    )
    if (p.explicitMmioMemAttr) {
      assert(io.req.bits.memAttr(3, 2) === 0.U, "NoSnp MemAttr must not request allocation or cache lookup")
      assert(
        Mux(io.req.bits.memAttr(1), io.req.bits.order === 3.U, io.req.bits.order === 2.U),
        "NoSnp Order must match Device EndpointOrder or Normal RequestOrder",
      )
      assert(io.req.bits.memAttr(1) || io.req.bits.memAttr(0), "bufferable Normal non-cacheable requests require EWA")
    } else {
      assert(io.req.bits.order <= 2.U, "MMIO request Order encoding is unsupported")
    }
    reqReg            := io.req.bits
    requestSrc        := io.l2NodeId
    requestTgt        := Sam.lookup(d.sam, io.req.bits.addr, io.homeNodeId)
    retried           := false.B
    retrySrc          := 0.U
    retryPCrdType     := 0.U
    writeMask         := 0.U
    writeCompErr      := 0.U
    writeCompletion   := false.B
    assert(readDatQueue.io.count === 0.U, "MMIO entry reused with unconsumed read data")
    readCompletion    := false.B
    readCompletionErr := 0.U
    readReceiptSeen   := false.B
    needsReadReceipt  := io.req.bits.order =/= 0.U
    readMask          := 0.U
    state             := Mux(isRead, sSendReq, sWriteDBID)
  }

  io.upRsp.valid         := state === sWriteDBID || state === sSendWriteComp
  io.upRsp.bits          := 0.U.asTypeOf(new CompactCHIDownRspFlit(c))
  io.upRsp.bits.txnID    := reqReg.txnID
  io.upRsp.bits.srcID    := reqReg.tgtID
  io.upRsp.bits.tgtID    := reqReg.srcID
  io.upRsp.bits.opcode   := Mux(state === sWriteDBID, CompactCHIOpcode.Rsp.DBIDResp, CompactCHIOpcode.Rsp.Comp)
  io.upRsp.bits.respErr  := Mux(state === sSendWriteComp, writeCompErr, 0.U)
  io.upRsp.bits.dbID     := Mux(state === sWriteDBID, mmioUpDBID, 0.U)
  io.upRsp.bits.traceTag := Mux(state === sSendWriteComp, writeCompTraceTag, reqReg.traceTag)
  when(state === sWriteDBID && io.upRsp.fire) {
    state := sCollectWrite
  }
  when(state === sSendWriteComp && io.upRsp.fire) {
    state := sIdle
  }

  val upDataIdValid = io.upDatIn.bits.dataID < p.beatCount.U
  io.upDatIn.ready := state === sCollectWrite && upDataIdValid
  when(io.upDatIn.fire) {
    assert(io.upDatIn.bits.txnID === mmioUpDBID, "MMIO write data TxnID does not match the saved DBID")
    assert(
      io.upDatIn.bits.srcID === reqReg.srcID && io.upDatIn.bits.tgtID === reqReg.tgtID,
      "MMIO write data node context does not match the saved request",
    )
    assert(
      io.upDatIn.bits.opcode === CompactCHIOpcode.Dat.NonCopyBackWrData,
      "MMIO write data uses an unsupported Compact CHI DAT opcode",
    )
    assert(io.upDatIn.bits.traceTag === reqReg.traceTag, "MMIO write data TraceTag does not match the saved request")
    assert(
      reqReg.size === 6.U || io.upDatIn.bits.dataID === reqReg.addr(5),
      "partial MMIO write data beat does not match the saved byte address",
    )
    assert(
      reqReg.opcode =/= CompactCHIOpcode.Req.WriteNoSnpFull || io.upDatIn.bits.byteEnable.andR,
      "WriteNoSnpFull requires every byte enable",
    )
    assert(!writeMask(io.upDatIn.bits.dataID(0)), "duplicate MMIO write data beat")
    writeData(io.upDatIn.bits.dataID(0))   := io.upDatIn.bits.data
    writeByteEn(io.upDatIn.bits.dataID(0)) := io.upDatIn.bits.byteEnable
    val nextMask = writeMask | UIntToOH(io.upDatIn.bits.dataID, p.beatCount)
    writeMask := nextMask
    when(nextMask === Mux(reqReg.size === 6.U, Fill(p.beatCount, 1.U(1.W)), UIntToOH(reqReg.addr(5), p.beatCount))) {
      state := sSendReq
    }
  }

  val requestIsWrite = reqReg.opcode === CompactCHIOpcode.Req.WriteNoSnpPtl ||
    reqReg.opcode === CompactCHIOpcode.Req.WriteNoSnpFull
  io.downReq.valid                  := state === sSendReq
  io.downReq.bits                   := 0.U.asTypeOf(new chi.CHIREQ(d))
  io.downReq.bits.txnID             := mmioDownTxn
  io.downReq.bits.srcID             := requestSrc
  io.downReq.bits.tgtID             := requestTgt
  io.downReq.bits.opcode            := Mux(
    requestIsWrite,
    Mux(
      reqReg.opcode === CompactCHIOpcode.Req.WriteNoSnpFull,
      DownstreamOpcode.WriteNoSnpFull,
      DownstreamOpcode.WriteNoSnpPtl,
    ),
    DownstreamOpcode.ReadNoSnp,
  )
  io.downReq.bits.size              := reqReg.size
  io.downReq.bits.addr              := reqReg.addr
  io.downReq.bits.ns                := reqReg.ns
  io.downReq.bits.order             := reqReg.order
  io.downReq.bits.memAttr.allocate  := false.B
  io.downReq.bits.memAttr.cacheable := false.B
  io.downReq.bits.memAttr.device    := (if (p.explicitMmioMemAttr) reqReg.memAttr(1) else true.B)
  io.downReq.bits.memAttr.ewa       := (if (p.explicitMmioMemAttr) reqReg.memAttr(0) else false.B)
  io.downReq.bits.traceTag          := reqReg.traceTag
  // All request fields come from the saved context; only Retry fields change.
  io.downReq.bits.allowRetry        := !retried
  io.downReq.bits.pCrdType          := Mux(retried, retryPCrdType, 0.U)
  when(io.downReq.fire) {
    state := Mux(requestIsWrite, sWaitWriteDBID, sWaitRead)
  }

  val waitingWriteResponse = state === sWaitWriteDBID || state === sSendWriteData || state === sWaitWriteComp
  val writeCompletionNow   = io.downRsp.fire && waitingWriteResponse &&
    (io.downRsp.bits.opcode === DownstreamResponseOpcode.Comp ||
      io.downRsp.bits.opcode === DownstreamResponseOpcode.CompDBIDResp)
  val isRetryAck           = io.downRsp.bits.opcode === DownstreamResponseOpcode.RetryAck
  val isPCrdGrant          = io.downRsp.bits.opcode === DownstreamResponseOpcode.PCrdGrant
  val isReadReceipt        = io.downRsp.bits.opcode === DownstreamResponseOpcode.ReadReceipt
  io.downRsp.ready     := waitingWriteResponse || state === sWaitRead || state === sWaitCredit
  when(io.downRsp.fire) {
    assert(
      io.downRsp.bits.txnID === mmioDownTxn &&
        io.downRsp.bits.srcID === requestTgt && io.downRsp.bits.tgtID === requestSrc,
      "MMIO downstream response does not match the saved request context",
    )
    when(isRetryAck) {
      assert(
        !retried && (state === sWaitRead || state === sWaitWriteDBID),
        "MMIO RetryAck is not for a first-attempt request",
      )
      assert(
        !readDatValid && readMask === 0.U && !readCompletion && !writeCompletion,
        "MMIO RetryAck followed acceptance of the request",
      )
      retrySrc      := io.downRsp.bits.srcID
      retryPCrdType := io.downRsp.bits.pCrdType
      retried       := true.B
      state         := sWaitCredit
    }.elsewhen(isPCrdGrant) {
      assert(
        state === sWaitCredit && io.downRsp.bits.srcID === retrySrc &&
          io.downRsp.bits.pCrdType === retryPCrdType,
        "MMIO received a credit without a matching RetryAck",
      )
      when(
        state === sWaitCredit && io.downRsp.bits.srcID === retrySrc &&
          io.downRsp.bits.pCrdType === retryPCrdType
      )(state := sSendReq)
    }.otherwise {
      assert(!reqReg.traceTag || io.downRsp.bits.traceTag, "MMIO downstream response cleared a required TraceTag")
      when(state === sWaitRead) {
        assert(
          io.downRsp.bits.opcode === DownstreamResponseOpcode.RespSepData || isReadReceipt,
          "MMIO read received an unexpected downstream response",
        )
      }.otherwise {
        assert(
          waitingWriteResponse &&
            (io.downRsp.bits.opcode === DownstreamResponseOpcode.DBIDResp ||
              io.downRsp.bits.opcode === DownstreamResponseOpcode.DBIDRespOrd ||
              io.downRsp.bits.opcode === DownstreamResponseOpcode.CompDBIDResp ||
              io.downRsp.bits.opcode === DownstreamResponseOpcode.Comp),
          "MMIO write received an unexpected downstream response",
        )
      }
    }
  }
  when(io.downRsp.fire && state === sWaitRead && isReadReceipt) {
    readReceiptSeen := true.B
  }
  // An issued ordered read without its ReadReceipt; RetryAck leaves sWaitRead.
  io.waitOnReadReceipt := state === sWaitRead && needsReadReceipt && !readReceiptSeen
  when(
    io.downRsp.fire && state === sWaitRead &&
      io.downRsp.bits.opcode === DownstreamResponseOpcode.RespSepData
  ) {
    readCompletion    := true.B
    readCompletionErr := io.downRsp.bits.respErr
  }
  when(
    io.downRsp.fire && state === sWaitWriteDBID &&
      (io.downRsp.bits.opcode === DownstreamResponseOpcode.DBIDResp ||
        io.downRsp.bits.opcode === DownstreamResponseOpcode.DBIDRespOrd ||
        io.downRsp.bits.opcode === DownstreamResponseOpcode.CompDBIDResp)
  ) {
    // DBID controls data routing independently of completion arrival.
    writeTgt      := io.downRsp.bits.srcID
    writeTxn      := io.downRsp.bits.dbID
    writeTraceTag := io.downRsp.bits.traceTag
    sendBeat      := Mux(reqReg.size === 6.U, 0.U, reqReg.addr(5))
    state         := sSendWriteData
  }

  when(writeCompletionNow) {
    writeCompletion   := true.B
    writeCompErr      := io.downRsp.bits.respErr
    writeCompTraceTag := io.downRsp.bits.traceTag
    when(state === sWaitWriteComp)(state := sSendWriteComp)
  }

  io.downTxDat.valid           := state === sSendWriteData
  io.downTxDat.bits            := 0.U.asTypeOf(new chi.CHIDAT(d))
  io.downTxDat.bits.txnID      := writeTxn
  io.downTxDat.bits.srcID      := requestSrc
  io.downTxDat.bits.tgtID      := writeTgt
  io.downTxDat.bits.opcode     := DownstreamDataOpcode.NonCopyBackWrData
  io.downTxDat.bits.dataID     := Mux(sendBeat === 0.U, 0.U, 2.U)
  io.downTxDat.bits.data       := writeData(sendBeat)
  io.downTxDat.bits.dataCheck  := CHIDataIntegrity.oddParity(writeData(sendBeat), d.dataCheckBits)
  io.downTxDat.bits.byteEnable := writeByteEn(sendBeat)
  io.downTxDat.bits.ccID       := reqReg.addr(5, 4)
  io.downTxDat.bits.traceTag   := writeTraceTag
  when(io.downTxDat.fire) {
    when(reqReg.size =/= 6.U || sendBeat === 1.U) {
      // Completion and the final data handshake may arrive in either order,
      // including the same cycle. Both obligations precede the upstream Comp.
      state := Mux(writeCompletion || writeCompletionNow, sSendWriteComp, sWaitWriteComp)
    }.otherwise {
      sendBeat := 1.U
    }
  }

  io.downDat.ready          := state === sWaitRead && readDatQueue.io.enq.ready
  readDatQueue.io.enq.valid := io.downDat.valid && state === sWaitRead
  readDatQueue.io.enq.bits  := io.downDat.bits
  when(io.downDat.fire) {
    assert(
      io.downDat.bits.txnID === mmioDownTxn &&
        io.downDat.bits.srcID === requestTgt && io.downDat.bits.tgtID === requestSrc,
      "MMIO downstream data does not match the saved request context",
    )
    assert(!reqReg.traceTag || io.downDat.bits.traceTag, "MMIO downstream data cleared a required TraceTag")
    assert(
      io.downDat.bits.opcode === DownstreamDataOpcode.CompData ||
        io.downDat.bits.opcode === DownstreamDataOpcode.DataSepResp,
      "MMIO read received an unexpected downstream data opcode",
    )
  }
  // As CoupledL2 MMIOBridge: a DataCheck error is fail-fast. The DERR fold below
  // is only the synthesis fallback once assertions are removed; Poison is legal.
  assert(
    !io.downDat.fire ||
      !CHIDataIntegrity.checkError(io.downDat.bits.data, io.downDat.bits.dataCheck, d.dataCheckBits),
    "MMIO downstream read data has a DataCheck error",
  )
  when(
    io.downDat.fire &&
      (CHIDataIntegrity.checkError(io.downDat.bits.data, io.downDat.bits.dataCheck, d.dataCheckBits) ||
        io.downDat.bits.poison.orR)
  ) {
    readDatQueue.io.enq.bits.respErr := chi.RespErrEncodings.DERR
  }

  readDatQueue.io.deq.ready := io.upDat.ready &&
    (!needsReadReceipt || readReceiptSeen) &&
    (readDatReg.opcode =/= DownstreamDataOpcode.DataSepResp || readCompletion)
  io.upDat.valid            := readDatValid &&
    (!needsReadReceipt || readReceiptSeen) &&
    (readDatReg.opcode =/= DownstreamDataOpcode.DataSepResp || readCompletion)
  io.upDat.bits             := 0.U.asTypeOf(new CompactCHIDownDatFlit(c))
  io.upDat.bits.txnID       := reqReg.txnID
  io.upDat.bits.srcID       := reqReg.tgtID
  io.upDat.bits.tgtID       := reqReg.srcID
  io.upDat.bits.opcode      := CompactCHIOpcode.Dat.CompData
  io.upDat.bits.respErr     := Mux(
    readDatReg.respErr === chi.RespErrEncodings.NDERR || readCompletionErr === chi.RespErrEncodings.NDERR,
    chi.RespErrEncodings.NDERR,
    Mux(
      readDatReg.respErr === chi.RespErrEncodings.DERR || readCompletionErr === chi.RespErrEncodings.DERR,
      chi.RespErrEncodings.DERR,
      readDatReg.respErr,
    ),
  )
  io.upDat.bits.resp        := readDatReg.resp
  io.upDat.bits.dataID      := Mux(readDatReg.dataID === 2.U, 1.U, 0.U)
  io.upDat.bits.data        := readDatReg.data
  io.upDat.bits.traceTag    := readDatReg.traceTag
  when(io.upDat.fire) {
    val nextReadMask = readMask | Mux(readDatReg.dataID === 2.U, 2.U, 1.U)
    readMask := nextReadMask
    when(reqReg.size =/= 6.U || nextReadMask === Fill(p.beatCount, 1.U(1.W))) {
      state := sIdle
    }
  }

  assert(!io.req.valid || isRead || isWrite, "MMIOBridge accepts only ReadNoSnp and WriteNoSnp requests")
}

/** Multi-entry MMIO shell. Each entry is single-outstanding; channel arbiters and response routing are shared at this
  * level.
  */
class MMIOBridge(c: CompactCHIParams, d: CHIParams, p: CacheParams) extends Module {
  require(
    c.dataBits == 256 && d.dataBits == 256 && p.beatCount == 2,
    "MMIOBridge implements two 256-bit beats per 64-byte line",
  )
  val io         = IO(new Bundle {
    val req        = Flipped(Decoupled(new CompactCHIReqFlit(c, p.wayBits)))
    val upDatIn    = Flipped(Decoupled(new CompactCHIUpDatFlit(c)))
    val upRsp      = Decoupled(new CompactCHIDownRspFlit(c))
    val upDat      = Decoupled(new CompactCHIDownDatFlit(c))
    val downReq    = Decoupled(new chi.CHIREQ(d))
    val downRsp    = Flipped(Decoupled(new chi.CHIRSP(d)))
    val downDat    = Flipped(Decoupled(new chi.CHIDAT(d)))
    val downTxDat  = Decoupled(new chi.CHIDAT(d))
    val l2NodeId   = Input(UInt(d.nodeIdBits.W))
    val homeNodeId = Input(UInt(d.nodeIdBits.W))
    val busy       = Output(Bool())
  })
  val entries    = Seq.tabulate(p.mmioBridgeSize)(i => Module(new MMIOBridgeEntry(c, d, p, p.mmioBits)))
  val upRspArb   = Module(new StableArbiter(new CompactCHIDownRspFlit(c), p.mmioBridgeSize))
  val upDatArb   = Module(new StableArbiter(new CompactCHIDownDatFlit(c), p.mmioBridgeSize))
  val downReqArb = Module(new RoundRobinArbiter(new chi.CHIREQ(d), p.mmioBridgeSize))
  val downDatArb = Module(new StableArbiter(new chi.CHIDAT(d), p.mmioBridgeSize))

  val reqReady = VecInit(entries.map(_.io.req.ready))
  val reqId    = PriorityEncoder(reqReady)
  io.req.ready := reqReady.asUInt.orR
  val upDatMmio         = CompactCHIIdLayout.mmioValid(io.upDatIn.bits.txnID, c.dbidBits, p.mmioBits)
  val downRspMmio       = CompactCHIIdLayout.mmioValid(io.downRsp.bits.txnID, d.txnIdBits, p.mmioBits)
  val downDatMmio       = CompactCHIIdLayout.mmioValid(io.downDat.bits.txnID, d.txnIdBits, p.mmioBits)
  // Same as CoupledL2: no ReadNoSnp issues while an ordered read awaits its ReadReceipt.
  val waitOnReadReceipt = entries.map(_.io.waitOnReadReceipt).reduce(_ || _)
  for ((entry, i) <- entries.zipWithIndex) {
    entry.io.entryId    := i.U
    entry.io.l2NodeId   := io.l2NodeId
    entry.io.homeNodeId := io.homeNodeId
    entry.io.req.valid  := io.req.valid && reqId === i.U
    entry.io.req.bits   := io.req.bits

    upRspArb.io.in(i) <> entry.io.upRsp
    upDatArb.io.in(i) <> entry.io.upDat
    val blockRead = waitOnReadReceipt && entry.io.downReq.bits.opcode === DownstreamOpcode.ReadNoSnp
    downReqArb.io.in(i).valid := entry.io.downReq.valid && !blockRead
    downReqArb.io.in(i).bits  := entry.io.downReq.bits
    entry.io.downReq.ready    := downReqArb.io.in(i).ready && !blockRead
    downDatArb.io.in(i)       <> entry.io.downTxDat

    entry.io.upDatIn.valid := io.upDatIn.valid && io.upDatIn.bits.txnID(p.mmioBits - 1, 0) === i.U
    entry.io.upDatIn.bits  := io.upDatIn.bits
    entry.io.downRsp.valid := io.downRsp.valid && io.downRsp.bits.txnID(p.mmioBits - 1, 0) === i.U
    entry.io.downRsp.bits  := io.downRsp.bits
    entry.io.downDat.valid := io.downDat.valid && io.downDat.bits.txnID(p.mmioBits - 1, 0) === i.U
    entry.io.downDat.bits  := io.downDat.bits
  }
  io.upRsp <> upRspArb.io.out
  io.upDat         <> upDatArb.io.out
  io.downReq       <> downReqArb.io.out
  io.downTxDat     <> downDatArb.io.out
  io.upDatIn.ready := upDatMmio && entries.zipWithIndex
    .map { case (entry, i) =>
      entry.io.upDatIn.ready && io.upDatIn.bits.txnID(p.mmioBits - 1, 0) === i.U
    }
    .reduce(_ || _)
  io.downRsp.ready := entries.zipWithIndex
    .map { case (entry, i) =>
      entry.io.downRsp.ready && io.downRsp.bits.txnID(p.mmioBits - 1, 0) === i.U
    }
    .reduce(_ || _)
  io.downDat.ready := entries.zipWithIndex
    .map { case (entry, i) =>
      entry.io.downDat.ready && io.downDat.bits.txnID(p.mmioBits - 1, 0) === i.U
    }
    .reduce(_ || _)
  io.busy          := entries.map(_.io.busy).reduce(_ || _)
}
