// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache

import chisel3._
import chisel3.util._
import anserl2.compactchi.CompactCHIRequesterIO

import ansercore.Parameters
import ansercore.cache.dcache.missqueue.{CMOReq, CMOResp, MissForwardBeat, MissForwardRead, MissIdNotify}
import utils.CircularQueuePtr

class ReplayCarry(nWays: Int)(implicit p: Parameters) extends DCacheBundle {
  val real_way_en = UInt(nWays.W)
  val valid       = Bool()
}

class LQPtr(implicit p: Parameters) extends CircularQueuePtr[LQPtr](p.dcacheParameters.nLQEntries) {
  // With equal wrap flags the smaller index is older; with different flags the larger index is older.
  def isOlderThan(that: LQPtr): Bool =
    Mux(flag === that.flag, value < that.value, value > that.value)
}

class DCacheWordReq(implicit p: Parameters) extends DCacheBundle {
  val cmd   = UInt(M_SZ.W)
  val vaddr = UInt(VAddrBits.W)
  val id    = UInt(ReqIdWidth.W)
  val lqIdx = new LQPtr // Older loads win bank conflicts.
}

class DCacheExtraMeta(implicit p: Parameters) extends DCacheBundle {
  val access = Bool()
}

class DCacheWordResp(implicit p: Parameters) extends DCacheBundle {
  val data               = UInt(BankWordBits.W) // The LSU truncates and extends the 64-bit scalar.
  val id                 = UInt(ReqIdWidth.W)
  val miss               = Bool()
  val replay             = Bool()
  val need_fast_replay   = Bool()               // Replay subtype. Only handled requests wait for the MSHR.
  val replayCarry        = new ReplayCarry(NumWays)
  val mshr_id            = UInt(MissIdBits.W)
  val handled            = Bool()
  val real_miss          = Bool()
  val replacementUpdated = Bool()               // Did this load update replacement state?
}

class DCacheStoreRequestIO(implicit p: Parameters) extends DCacheBundle {
  val cmd       = UInt(M_SZ.W)
  val vaddr     = UInt(VAddrBits.W)
  val instrtype = UInt(SourceTypeWidth.W)
}

class DCacheLineResp(implicit p: Parameters) extends DCacheBundle {
  // cache req missed, send it to miss queue
  val miss   = Bool()
  // cache req nacked, replay it later
  val replay = Bool()
  val id     = UInt(ReqIdWidth.W)
}

class DCacheLineReq(implicit p: Parameters) extends DCacheBundle {
  val cmd   = UInt(M_SZ.W)
  val vaddr = UInt(VAddrBits.W)
  val addr  = UInt(PAddrBits.W)
  // The store buffer submits a full line. Each set mask bit enables one byte.
  val data  = UInt(BlockBits.W)
  val mask  = UInt(BlockBytes.W)
  val id    = UInt(ReqIdWidth.W)
}

class DCacheWordIO(implicit p: Parameters) extends DCacheBundle {
  val req  = DecoupledIO(new DCacheWordReq)
  val resp = Flipped(DecoupledIO(new DCacheWordResp))
}

// Replacement
class ReplacementAccessBundle(implicit p: Parameters) extends DCacheBundle {
  val set = UInt(SetBits.W)
  val way = UInt(WayBits.W)
}

class ReplacementWayReqIO(implicit p: Parameters) extends DCacheBundle {
  val set   = ValidIO(UInt(SetBits.W))
  val dmWay = Output(UInt(WayBits.W))
  val way   = Input(UInt(WayBits.W))
}

// Directions are relative to the LSU. DCache flips this interface at the top level.
class DCacheLoadIO(implicit p: Parameters) extends DCacheWordIO {
  val s1_kill                = Output(Bool())          // Cancel S1 on a TLB miss or exception.
  val s2_kill                = Output(Bool())          // Cancel S2 for PMP or MMIO handling.
  val s0_pc                  = Output(UInt(PCWidth.W)) // Core PC omits the instruction offset bits.
  val is128Req               = Output(Bool())          // Read two banks and return 64 bits at the requested address.
  val s1_paddr               = Output(UInt(PAddrBits.W))
  val s1_fast_replay         = Input(Bool())           // Bank conflict: the LSU can schedule a replay next cycle.
  val s1_disable_fast_wakeup = Input(Bool())           // Delay wakeup of instructions that depend on this load.
}

// Reserved for STA address checks. The top level currently takes stores from the store buffer.
class DCacheStoreIO(implicit p: Parameters) extends DCacheBundle {
  // Paddr in STA s1, used for hit check
  val s1_paddr = Output(UInt(PAddrBits.W))
  // TLB miss or Exception in STA s1, kill DCache req
  val s1_kill  = Output(Bool())
  // Access Fault or MMIO in STA s2, kill DCache req
  val s2_kill  = Output(Bool())
  // Debug PC
  val s2PC     = Output(UInt(PCWidth.W))

  val req  = DecoupledIO(new DCacheStoreRequestIO)
  val resp = Flipped(DecoupledIO(new DCacheBundle() {
    // this store misses (for now, not used)
    val miss     = Bool()
    // this store needs replay (for now, not used)
    val replay   = Bool()
    // tag error TODO: add logic
    val tagError = Bool()
  }))
}

// The store buffer supplies the address, full line and byte mask.
// Both hits and replays require a handshake. MainPipe or MissQueue retains the entry until acceptance.
class DCacheToSBufferIO(implicit p: Parameters) extends DCacheBundle {
  val req = Flipped(DecoupledIO(new DCacheLineReq))

  val main_pipe_hit_resp = DecoupledIO(new DCacheLineResp)

  val refill_hit_resp = DecoupledIO(new DCacheLineResp)

  val replay_resp = DecoupledIO(new DCacheLineResp)

  def hitResponses: Seq[DecoupledIO[DCacheLineResp]] = Seq(main_pipe_hit_resp, refill_hit_resp)
}

// The LSU issues one atomic request at a time, with separate line address and bank index fields.
class AtomicReq(implicit p: Parameters) extends DCacheBundle {
  val cmd      = UInt(M_SZ.W) // Atomic operation code.
  val addr     = UInt(PAddrBits.W)
  val vaddr    = UInt(VAddrBits.W)
  val word_idx = UInt(BankBits.W)
  val amoData  = UInt(QuadWordBits.W)
  val amoMask  = UInt(QuadWordBytes.W)
  val amoCmp   = UInt(QuadWordBits.W)
}

class AtomicResp(implicit p: Parameters) extends DCacheBundle {
  val data        = UInt(QuadWordBits.W) // SC returns 0 or 1. Other operations return the old value.
  val replay      = Bool()               // The LSU retries and ignores all other fields when set.
  val lr_sc_valid = Bool()               // Reservation validity at the decision point, not the SC result.
}

class AtomicWordIO(implicit p: Parameters) extends DCacheBundle {
  val req      = Flipped(DecoupledIO(new AtomicReq))
  val resp     = DecoupledIO(new AtomicResp)
  val lr_block = Output(Bool()) // Delay the next LR, but not SC, to prevent probe starvation.
}

class DCacheWFI(implicit p: Parameters) extends DCacheBundle {
  val req  = Input(Bool())
  val safe = Output(Bool())
}

/** DCache accepts requests and returns responses. */
class DCacheIO(implicit p: Parameters) extends DCacheBundle {
  val load    = Vec(LoadPipelineWidth, Flipped(new DCacheLoadIO))
  val store   = new DCacheToSBufferIO
  val atomics = new AtomicWordIO
  val cmoReq  = Flipped(DecoupledIO(new CMOReq))
  val cmoResp = DecoupledIO(new CMOResp)
  val wfi     = new DCacheWFI
  val l2      = new CompactCHIRequesterIO(chi, chiWayBits)

  val forwardChi   = Output(Valid(new MissForwardBeat))
  val forwardMshr  = new MissForwardRead
  val refillWakeup = DecoupledIO(new MissIdNotify)
  val loadReplay   = DecoupledIO(new MissIdNotify)
  val release      = Output(Valid(new Bundle {
    val paddr = UInt(PAddrBits.W)
  }))
}
