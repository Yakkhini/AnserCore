// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.missqueue

import chisel3._
import chisel3.util._
import anserl2.compactchi._

import ansercore.Parameters
import ansercore.cache.dcache.{DCacheBundle, DCacheLineResp, LQPtr}
import ansercore.cache.dcache.array.MetaData
import ansercore.cache.dcache.mainpipe.{MainPipeMsInfo, MainPipeRefillInfo, MainPipeReq}

class CMOReq(implicit p: Parameters) extends DCacheBundle {
  val opcode  = UInt(chi.reqOpcodeBits.W)
  val address = UInt(PAddrBits.W)
}

class CMOResp(implicit p: Parameters) extends DCacheBundle {
  val address = UInt(PAddrBits.W)
  val error   = Bool()
}

class MissWFI(implicit p: Parameters) extends DCacheBundle {
  val req  = Input(Bool())
  // Covers only MissQueue and CMO. The top level also checks WriteBackQueue and ProbeQueue.
  val safe = Output(Bool())
}

class MissForwardBeat(implicit p: Parameters) extends DCacheBundle {
  val id   = UInt(MissIdBits.W)
  val half = Bool()
  val data = UInt(chi.dataBits.W)
}

class MissForwardRead(implicit p: Parameters) extends DCacheBundle {
  val id   = Input(UInt(MissIdBits.W))
  val half = Input(Bool())
  val data = Output(Valid(UInt(chi.dataBits.W)))
}

class MissHint(implicit p: Parameters) extends DCacheBundle {
  val id   = UInt(MissIdBits.W)
  val half = Bool()
}

class MissIdNotify(implicit p: Parameters) extends DCacheBundle {
  val mshr_id = UInt(MissIdBits.W)
}

class MissNotify(implicit p: Parameters) extends DCacheBundle {
  val id    = UInt(MissIdBits.W)
  val addr  = UInt(PAddrBits.W)
  val alias = UInt(chi.tagAliasBits.W)
}

class MissSnoopNotice(implicit p: Parameters) extends DCacheBundle {
  val addr       = UInt(PAddrBits.W)
  val alias      = UInt(chi.tagAliasBits.W)
  // Local metadata encoding: I, SC, UC or UD.
  val finalCoh   = UInt(2.W)
  // The parent confirms that the buffer holds the only dirty copy to hand off.
  val takeBuffer = Bool()
  // SnpMakeInvalid only: discard the data without installing it or issuing another writeback.
  val drop       = Bool()
}

class MissSnoopHold(implicit p: Parameters) extends DCacheBundle {
  val addr  = UInt(PAddrBits.W)
  val alias = UInt(chi.tagAliasBits.W)
}

class MissClient(implicit p: Parameters) extends DCacheBundle {
  val valid  = Bool()
  val id     = UInt(ReqIdWidth.W)
  val source = UInt(SourceTypeWidth.W)
  val half   = Bool()
  val sent   = Bool()
}

class MissEntry(implicit p: Parameters) extends DCacheBundle {
  val busy           = Bool()
  val source         = UInt(SourceTypeWidth.W)
  val cmd            = UInt(M_SZ.W)
  val addr           = UInt(PAddrBits.W)
  val vaddr          = UInt(VAddrBits.W)
  val pc             = UInt(PCWidth.W)
  val alias          = UInt(chi.tagAliasBits.W)
  val isUpgrade      = Bool()
  val way            = UInt(NumWays.W)
  val opcode         = UInt(chi.reqOpcodeBits.W)
  val stash          = Bool()
  val dbid           = UInt(chi.dbidBits.W)
  val dbidValid      = Bool()
  val resp           = UInt(chi.respBits.W)
  val respErr        = UInt(chi.respErrBits.W)
  val traceTag       = Bool()
  val compId         = UInt(chi.downstreamNodeIdBits.W)
  val data           = UInt(BlockBits.W)
  val storeData      = UInt(BlockBits.W)
  val storeMask      = UInt(BlockBytes.W)
  val beatValid      = UInt(BeatsPerLine.W)
  val error          = Bool()
  val amoData        = UInt(QuadWordBits.W)
  val amoMask        = UInt(QuadWordBytes.W)
  val amoCmp         = UInt(QuadWordBits.W)
  val wordIdx        = UInt(BankBits.W)
  val txreqDone      = Bool()
  val dataDone       = Bool()
  val refillSent     = Bool()
  val refillInflight = Bool()
  val refillDone     = Bool()
  val installed      = Bool()
  val compackDone    = Bool()
  val snoopDone      = Bool()
  val pendingSnoop   = Bool()
  val snoopFinal     = UInt(2.W)
  val waitVictim     = Bool()
  val waitCnt        = UInt(log2Up(MissQueueConst.victimRetry).W)
  val wakeSent       = Bool()
  val replaySent     = Bool()
  val hintValid      = Bool()
  val hintHalf       = Bool()
  val clients        = Vec(MissQueueConst.nClients, new MissClient)
}

class MissQueueIO(implicit p: Parameters) extends DCacheBundle {
  val missReq  = Flipped(DecoupledIO(new MissReq))
  val missResp = Output(new MissResp)
  // Sample with missReq. A pending writeback to the same address blocks both allocation and merging.
  val wbBlock  = Input(Bool())

  val replaceQuery = Input(Valid(UInt(PAddrBits.W)))
  val replaceBlock = Output(Bool())

  val refill            = DecoupledIO(new MainPipeReq)
  val refillInfo        = Valid(new MainPipeRefillInfo)
  val refillError       = Output(Bool())
  val mainPipeInfo      = Input(new MainPipeMsInfo)
  val pendingQuery      = Input(Valid(UInt(MissIdBits.W)))
  val pendingInvalidate = Output(Bool())

  val cmoReq     = Flipped(DecoupledIO(new CMOReq))
  val cmoResp    = DecoupledIO(new CMOResp)
  val cmoQuery   = Output(Valid(UInt(PAddrBits.W)))
  val cmoWbBlock = Input(Bool())
  val wfi        = new MissWFI

  // Ports 0 and 1 serve the two load pipelines. Port 2 serves MainPipe.
  val occupySet  = Input(Vec(NumPipePorts, Valid(UInt(SetBits.W))))
  val occupyWay  = Output(Vec(NumPipePorts, UInt(NumWays.W)))
  val occupyFail = Output(Vec(NumPipePorts, Bool()))

  val txReq = DecoupledIO(new CompactCHIReqFlit(chi, chiWayBits))
  val rxDat = Flipped(DecoupledIO(new CompactCHIDownDatFlit(chi)))
  val rxRsp = Flipped(DecoupledIO(new CompactCHIDownRspFlit(chi)))
  val txRsp = DecoupledIO(new CompactCHIUpRspFlit(chi))

  val forwardChi  = Output(Valid(new MissForwardBeat))
  val forwardMshr = new MissForwardRead
  val l2Hint      = Input(Valid(new MissHint))
  val l2HintSeen  = Output(Vec(NumMissEntries, Bool()))

  val refillWakeup = DecoupledIO(new MissIdNotify)
  val loadReplay   = DecoupledIO(new MissIdNotify)
  val storeDone    = DecoupledIO(new DCacheLineResp)
  val storeReplay  = DecoupledIO(new DCacheLineResp)

  val snoop      = Input(Valid(new MissSnoopNotice))
  // SnpMakeInvalid in ProbeQueue, including one being handed to MainPipe this cycle.
  val probeDrop  = Input(Vec(NumProbeEntries, Valid(new MissSnoopHold)))
  val bufferTake = Input(Valid(UInt(MissIdBits.W)))
  val bufferData = Output(UInt(BlockBits.W))
  // Data has arrived but the entry is still live. ProbeQueue holds snoops for the same address.
  val snoopHold  = Output(Vec(NumMissEntries, Valid(new MissSnoopHold)))

  val entryValid = Output(Vec(NumMissEntries, Bool()))
  val entryAddr  = Output(Vec(NumMissEntries, UInt(PAddrBits.W)))
  val entryAlias = Output(Vec(NumMissEntries, UInt(chi.tagAliasBits.W)))
  val entryError = Output(Vec(NumMissEntries, Bool()))
}

class MissReqWithoutStoreData(implicit p: Parameters) extends DCacheBundle {
  val source        = UInt(SourceTypeWidth.W)
  val cmd           = UInt(M_SZ.W)
  val addr          = UInt(PAddrBits.W)
  val vaddr         = UInt(VAddrBits.W)
  val pc            = UInt(PCWidth.W)
  val lqIdx         = new LQPtr
  val fullOverwrite = Bool()
  val wordIdx       = UInt(BankBits.W)
  val amoData       = UInt(QuadWordBits.W)
  val amoMask       = UInt(QuadWordBytes.W)
  val amoCmp        = UInt(QuadWordBits.W)
  val reqCoh        = new MetaData
  val id            = UInt(ReqIdWidth.W)
  // Upgrade SC to Unique. Compact-CHI has no BtoT transaction.
  // Partial stores, atomics and write prefetches use ReadUnique; full lines use MakeUnique. Keep the hit way.
  val scToUnique    = Bool()
  val occupyWay     = UInt(NumWays.W)
  val cancel        = Bool()

  def isFromLoad  = source === LOAD_SOURCE.U
  def isFromStore = source === STORE_SOURCE.U
  def isFromAMO   = source === AMO_SOURCE.U
}

class MissReqStoreData(implicit p: Parameters) extends DCacheBundle {
  val storeData = UInt(BlockBits.W)
  val storeMask = UInt(BlockBytes.W)
}

class MissReq(implicit p: Parameters) extends MissReqWithoutStoreData {
  val storeData = UInt(BlockBits.W)
  val storeMask = UInt(BlockBytes.W)

  def toMissReqStoreData(): MissReqStoreData = {
    val out = Wire(new MissReqStoreData)
    out.storeData := storeData
    out.storeMask := storeMask
    out
  }
}

class MissResp(implicit p: Parameters) extends DCacheBundle {
  val id       = UInt(MissIdBits.W)
  val handled  = Bool()
  val merged   = Bool()
  // A matching MSHR cannot merge this request. Atomics must replay rather than stall S2.
  val sameAddr = Bool()
}
