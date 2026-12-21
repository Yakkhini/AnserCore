// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.mainpipe

import chisel3._
import chisel3.util._

import ansercore.Parameters
import ansercore.cache.dcache.{
  AtomicReq,
  AtomicResp,
  DCacheBundle,
  DCacheLineReq,
  DCacheLineResp,
  ReplacementAccessBundle,
}
import ansercore.cache.dcache.array.{
  DataLineReadReq,
  DataLineReadResp,
  DataWriteReq,
  MetaData,
  MetaReadReq,
  MetaWriteReq,
  TagReadReq,
  TagWriteReq,
}
import ansercore.cache.dcache.missqueue.{MissReq, MissResp, MissSnoopNotice}
import ansercore.cache.dcache.writebackqueue.WriteBackReq

// Messages exchanged with other DCache modules
class MainPipeReq(implicit p: Parameters) extends DCacheBundle {
  val cmd        = UInt(M_SZ.W) // Memory operation code.
  val vaddr      = UInt(VAddrBits.W)
  val addr       = UInt(PAddrBits.W)
  val tagAlias   = UInt(chi.tagAliasBits.W)
  val id         = UInt(ReqIdWidth.W)
  val missId     = UInt(MissIdBits.W)
  val pc         = UInt(PCWidth.W)
  // Index of a 64-bit bank, not a byte address. AMOCAS.Q uses this bank and the next one.
  val wordIdx    = UInt(BankBits.W)
  val amoData    = UInt(QuadWordBits.W)
  val amoMask    = UInt(QuadWordBytes.W)
  val amoCmp     = UInt(QuadWordBits.W)
  // ProbeQueue passes CompactCHIOpcode.Snp through unchanged. Refills ignore this field.
  val probeOp    = UInt(chi.snpOpcodeBits.W)
  val needData   = Bool()
  // Original L2 snoop ID. Only probes use it; refills and atomics supply zero.
  val snpTxnId   = UInt(chi.txnIdBits.W)
  // One-hot way mask. Zero means MissQueue has not selected a way yet.
  val replaceWay = UInt(NumWays.W)
}

class MainPipeRefillInfo(implicit p: Parameters) extends DCacheBundle {
  val data      = UInt(BlockBits.W)
  val retUnique = Bool()
  val passDirty = Bool()
  val storeData = UInt(BlockBits.W)
  val storeMask = UInt(BlockBytes.W)
  // An L2 respErr, duplicate beat or invalid opcode prevents both installation and writeback of this data.
  val error     = Bool()
}

class MainPipeProbeResp(implicit p: Parameters) extends DCacheBundle {
  val id        = UInt(ReqIdWidth.W)
  val hit       = Bool()
  val coh       = UInt(2.W)
  val hasData   = Bool()
  val passDirty = Bool()
}

class MainPipeMsInfo(implicit p: Parameters) extends DCacheBundle {
  // Identify a refill from S2 registers alone so MissQueue can select refillInfo.
  val s2Refill     = Bool()
  val s2Wait       = Bool()
  val s2MissId     = UInt(MissIdBits.W)
  val s3Done       = Bool()
  val s3MissId     = UInt(MissIdBits.W)
  val installed    = Bool()
  val finalCoh     = UInt(2.W)
  val suggestValid = Bool()
  val suggestWay   = UInt(WayBits.W)
}

// MainPipe module IO
class MainPipeIO(implicit p: Parameters) extends DCacheBundle {
  val probe  = Flipped(DecoupledIO(new MainPipeReq))
  val refill = Flipped(DecoupledIO(new MainPipeReq))
  val store  = Flipped(DecoupledIO(new DCacheLineReq))
  val atomic = Flipped(DecoupledIO(new AtomicReq))

  val tagRead   = DecoupledIO(new TagReadReq)
  val tagResp   = Input(Vec(NumWays, UInt(TagBits.W)))
  val metaRead  = DecoupledIO(new MetaReadReq)
  val metaResp  = Input(Vec(NumWays, new MetaData))
  val dataRead  = DecoupledIO(new DataLineReadReq)
  val dataResp  = Flipped(Valid(new DataLineReadResp))
  val tagWrite  = DecoupledIO(new TagWriteReq)
  val metaWrite = DecoupledIO(new MetaWriteReq)
  val dataWrite = DecoupledIO(new DataWriteReq)

  val missReq           = DecoupledIO(new MissReq)
  val missResp          = Input(new MissResp)
  val refillInfo        = Flipped(Valid(new MainPipeRefillInfo))
  // MissQueue must sample s3Done, installed and suggestValid in the S3 completion cycle; they are pulses.
  val mainPipeInfo      = Output(new MainPipeMsInfo)
  // Query this MSHR before the S3 metadata write. The parent returns pendingInvalidate in the same cycle.
  val pendingSnoop      = Output(Valid(UInt(MissIdBits.W)))
  val pendingInvalidate = Input(Bool())
  val occupySet         = Output(Valid(UInt(SetBits.W)))
  val occupyWay         = Input(UInt(NumWays.W))
  val occupyFail        = Input(Bool())
  // MissQueue reports in the same cycle whether the physical victim line selected in S1 already has an MSHR.
  val replaceQuery      = Output(Valid(UInt(PAddrBits.W)))
  val replaceBlock      = Input(Bool())
  val wbQuery           = Output(Valid(UInt(PAddrBits.W)))
  val wbBlock           = Input(Bool())

  // Matches WriteBackQueue.req so the top level can connect them directly with <>.
  val wbReq       = DecoupledIO(new WriteBackReq)
  val probeResp   = DecoupledIO(new MainPipeProbeResp)
  val atomicResp  = DecoupledIO(new AtomicResp)
  val storeHit    = DecoupledIO(new DCacheLineResp)
  val storeReplay = DecoupledIO(new DCacheLineResp)

  val lrscBlockedBlock = Output(Valid(UInt(PAddrBits.W)))
  val updateResvSet    = Output(Bool())
  val invalidResvSet   = Input(Bool())
  val blockLR          = Output(Bool())

  // Load hits also update this PLRU. MainPipe's own update has priority.
  // Both loads can update in one cycle. Port 0 serves LoadPipe 0.
  val replaceAccess = Vec(LoadPipelineWidth, Flipped(Valid(new ReplacementAccessBundle)))
  // Notify MissQueue on probe completion. Use the snoop's requested finalCoh, not I merely because the array missed.
  val snoopNotice   = Output(Valid(new MissSnoopNotice))
  val busy          = Output(Bool())
}

// Internal pipeline state
class MainPipeHold(implicit p: Parameters) extends DCacheBundle {
  val src        = UInt(2.W)
  val cmd        = UInt(M_SZ.W)
  val vaddr      = UInt(VAddrBits.W)
  val addr       = UInt(PAddrBits.W)
  val set        = UInt(SetBits.W)
  val id         = UInt(ReqIdWidth.W)
  val missId     = UInt(MissIdBits.W)
  val pc         = UInt(PCWidth.W)
  val storeData  = UInt(BlockBits.W)
  val storeMask  = UInt(BlockBytes.W)
  val wordIdx    = UInt(BankBits.W)
  val amoData    = UInt(QuadWordBits.W)
  val amoMask    = UInt(QuadWordBytes.W)
  val amoCmp     = UInt(QuadWordBits.W)
  val probeOp    = UInt(chi.snpOpcodeBits.W)
  val needData   = Bool()
  val snpTxnId   = UInt(chi.txnIdBits.W)
  val replaceWay = UInt(NumWays.W)
}
