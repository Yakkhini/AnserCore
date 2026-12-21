// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.writebackqueue

import chisel3._
import chisel3.util._
import anserl2.compactchi._

import ansercore.Parameters
import ansercore.cache.dcache.DCacheBundle

class WriteBackReq(implicit p: Parameters) extends DCacheBundle {
  val data      = UInt(BlockBits.W)
  val addr      = UInt(PAddrBits.W)
  val opcode    = UInt(3.W)
  val resp      = UInt(chi.respBits.W)
  val passDirty = Bool()
  val respErr   = UInt(chi.respErrBits.W)
  val snpTxnId  = UInt(chi.txnIdBits.W)
}

class WriteBackEntry(implicit p: Parameters) extends DCacheBundle {
  val busy      = Bool()
  val opcode    = UInt(3.W)
  val resp      = UInt(chi.respBits.W)
  val respErr   = UInt(chi.respErrBits.W)
  val passDirty = Bool()
  val snpTxnId  = UInt(chi.txnIdBits.W)
  val addr      = UInt(PAddrBits.W)
  val data      = UInt(BlockBits.W)
  val dataReady = Bool()
  val dbid      = UInt(chi.dbidBits.W)
  val dbidValid = Bool()
  val compGot   = Bool()
  val dataSent  = Bool()
  val rspSeen   = Bool()
  val compSrc   = UInt(chi.downstreamNodeIdBits.W)
  val traceTag  = Bool()
  val state     = UInt(2.W)
  val beatsLeft = UInt(BeatCountBits.W)
}

class WriteBackWFI(implicit p: Parameters) extends DCacheBundle {
  val req  = Input(Bool())
  // All 18 writeback entries are empty. The top level also checks MissQueue and ProbeQueue.
  val safe = Output(Bool())
}

class WriteBackQueueIO(implicit p: Parameters) extends DCacheBundle {
  val req   = Flipped(DecoupledIO(new WriteBackReq))
  val txEvt = DecoupledIO(new CompactCHIEvtFlit(chi, chiWayBits))
  val txDat = DecoupledIO(new CompactCHIUpDatFlit(chi))
  // The top level arbitrates this dataless SnpResp against CompAck before sending it to L2.
  val txRsp = DecoupledIO(new CompactCHIUpRspFlit(chi))
  // Accept IDs 17-34 only. The top level routes the others to MissQueue or CMO.
  val rxRsp = Flipped(DecoupledIO(new CompactCHIDownRspFlit(chi)))

  // Ports 0 and 1 serve loads, 2 MainPipe and 3 CMO. Assert block for a matching address in the queue.
  val blockQuery = Input(Vec(NumWriteBackQueries, Valid(UInt(PAddrBits.W))))
  val block      = Output(Vec(NumWriteBackQueries, Bool()))
  val wfi        = new WriteBackWFI
}
