// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem

import chisel3._
import chisel3.util.{Cat, Decoupled, Fill, MuxLookup, RegEnable, Valid}

import ansercore.CoreConstant.XLEN
import ansercore.cache.dcache.{DCacheWordReq, DCacheWordResp, LQPtr, MemoryOpConstants}
import ansercore.mmu.MMUHelpers
import ansercore.mmu.l1tlb.{DTLBReq, DTLBResp}

/** Handle Load Instructions
  *
  * Generate address by input operands, translate virtual address to physical address, and access memory to get data.
  *
  * ==Submodules==
  *
  * In Load Unit pipeline stages is wrapped into independent submodules for better verification and debugging.
  *
  * ==Interface==
  *
  * ==Transactions==
  *
  * ==Pipeline Design==
  *
  *   - [[LoadUnitS0]]: Generate address then send request to MMU L1 TLB and VIPT DCache
  *   - [[LoadUnitS1]]: Get physical address from TLB response and send to DCache
  *   - [[LoadUnitS2]]: Get data from DCache response then send to backend module
  *
  * ==State Machine==
  *
  * There is no explicit state machine management in Load Unit since it's a non-blocking implementation.
  */
class LoadUnit extends MemModule {
  val io = IO(new LoadUnitIO)

  val s0 = Module(new LoadUnitS0)
  val s1 = Module(new LoadUnitS1)
  val s2 = Module(new LoadUnitS2)

  // S0 connections
  /// Input
  s0.io.issue        <> io.issue
  /// Output
  io.dtlb.req        <> s0.io.dtlbReq
  io.dcache.req      <> s0.io.dcacheReq
  io.dcache.s0_pc    := s0.io.dcachePC
  io.dcache.is128Req := false.B // TODO: connect when unaligned 128-bit load is supported

  // S0 -> S1 pipeline register
  s1.io.in.valid := RegNext(s0.io.out.valid, false.B)
  s1.io.in.bits  := RegEnable(s0.io.out.bits, s0.io.out.valid)

  // S1 connections
  /// Input
  s1.io.dtlbResp     := io.dtlb.resp
  /// Output
  io.dcache.s1_paddr := s1.io.dcachePaddr
  io.dcache.s1_kill  := s1.io.dcacheKill

  // S1 -> S2 pipeline register
  s2.io.in.valid := RegNext(s1.io.out.valid, false.B)
  s2.io.in.bits  := RegEnable(s1.io.out.bits, s1.io.out.valid)

  // S2 connections
  /// Input
  s2.io.dcacheResp  <> io.dcache.resp
  /// Output
  io.dcache.s2_kill := s2.io.dcacheKill

  io.wb <> s2.io.wb
}

class LoadUnitS0 extends MemModule with MMUHelpers with MemoryOpConstants {
  val io = IO(new LoadUnitS0IO)

  // Address Generation Unit: Immediate number value + source register value
  // Sign-extend 12-bit offset and add to 64-bit base register
  val fullVaddr = (io.issue.bits.src.asSInt + io.issue.bits.imm).asUInt
  val vaddr     = fullVaddr(vaddrWidth - 1, 0)

  // TODO: check Sv48/Sv39 canonical upper bits fullVaddr(XLEN - 1, vaddrWidth) and misalignment

  // Only start pipeline and send TLB request when DCache is ready to accept request, otherwise stall and backpressure
  // issue stage.
  io.dcacheReq.valid := io.issue.valid
  io.issue.ready     := io.dcacheReq.ready
  val s0Fire = io.issue.fire

  // TLB request bits
  io.dtlbReq.valid    := s0Fire
  io.dtlbReq.bits.vpn := getVPN(vaddr)

  // DCache request bits
  io.dcacheReq.bits.cmd   := M_XRD
  io.dcacheReq.bits.vaddr := vaddr
  io.dcacheReq.bits.id    := 0.U                     // TODO: populate from lqIdx.value once lqIdx is added
  io.dcacheReq.bits.lqIdx := 0.U.asTypeOf(new LQPtr) // TODO: populate from io.issue.bits.lqIdx
  io.dcachePC             := io.issue.bits.pc

  // Output to S1 stage
  io.out.valid              := s0Fire
  io.out.bits               := 0.U.asTypeOf(new LoadUnitStageBundle)
  io.out.bits.pc            := io.issue.bits.pc
  io.out.bits.signed        := io.issue.bits.signed
  io.out.bits.size          := io.issue.bits.size
  io.out.bits.robIdx        := io.issue.bits.robIdx
  io.out.bits.prdIdx        := io.issue.bits.prdIdx
  io.out.bits.rfWriteEnable := io.issue.bits.rfWriteEnable
  io.out.bits.vaddr         := vaddr
  io.out.bits.is128Req      := false.B // TODO: set for unaligned loads crossing an 8-byte bank boundary
}

class LoadUnitS1 extends MemModule {
  val io = IO(new LoadUnitS1IO)

  // Receive TLB response and generate physical address
  val paddr    = Cat(io.dtlbResp.ppn, io.in.bits.vaddr(PageOffsetWidth - 1, 0))
  val tlbMiss  = !io.dtlbResp.hit
  val tlbFault = io.dtlbResp.pageFault || io.dtlbResp.accessFault

  // Send physical address to DCache for tag lookup, or cancel this operation if TLB miss or fault occurs.
  // TODO: Canceled operations will be sent to Replay Queue and replay it later when there has no exceptions.
  io.dcachePaddr := paddr
  io.dcacheKill  := io.in.valid && (tlbMiss || tlbFault)

  // Output to S2 stage
  /// TODO: propagate pageFault/accessFault to S2 once exception writeback is added
  io.out.valid        := io.in.valid && !tlbFault
  io.out.bits         := io.in.bits
  io.out.bits.paddr   := paddr
  io.out.bits.tlbMiss := tlbMiss
}

class LoadUnitS2 extends MemModule {
  val io = IO(new LoadUnitS2IO)

  // Receive DCache response and check status.
  // DCache.LoadPipe S2 must never be backpressured
  // TODO: assert dcacheKill on PMP/PMA access fault, MMIO, or pipeline flush
  io.dcacheKill       := false.B
  io.dcacheResp.ready := true.B
  val dcacheHit = io.dcacheResp.valid && !io.dcacheResp.bits.miss && !io.dcacheResp.bits.replay
  val rawData   = io.dcacheResp.bits.data

  // Align load data when it's not 128-bit load request.
  val byteOffset  = io.in.bits.vaddr(2, 0)
  val alignedData = Mux(io.in.bits.is128Req, rawData, rawData >> Cat(byteOffset, 0.U(3.W)))

  // Truncate and sign/zero-extend data according to load size and signedness
  val loadData = MuxLookup(io.in.bits.size, alignedData)(
    Seq(
      LoadSize.byte  -> Cat(Fill(XLEN - 8, io.in.bits.signed && alignedData(7)), alignedData(7, 0)),
      LoadSize.half  -> Cat(Fill(XLEN - 16, io.in.bits.signed && alignedData(15)), alignedData(15, 0)),
      LoadSize.word  -> Cat(Fill(XLEN - 32, io.in.bits.signed && alignedData(31)), alignedData(31, 0)),
      LoadSize.dword -> alignedData,
    )
  )

  // TODO: report to ReplayQueue on tlbMiss, dcache miss/replay, or !io.wb.ready

  // Send write back signals
  val canWriteBack = io.in.valid && !io.in.bits.tlbMiss && !io.dcacheKill && dcacheHit
  io.wb.valid              := canWriteBack
  io.wb.bits.data          := loadData
  io.wb.bits.robIdx        := io.in.bits.robIdx
  io.wb.bits.prdIdx        := io.in.bits.prdIdx
  io.wb.bits.rfWriteEnable := io.in.bits.rfWriteEnable
}

/** Pipeline stage payload carried across [[LoadUnitS0]], [[LoadUnitS1]], and [[LoadUnitS2]]. */
class LoadUnitStageBundle extends MemBundle {
  // Propagated from IssueToLoadIO
  // TODO: Copy-Paste Style
  val pc            = UInt(PCWidth.W)
  val signed        = Bool()
  val size          = LoadSize()
  val robIdx        = UInt(100.W)
  val prdIdx        = UInt(100.W)
  val rfWriteEnable = Bool()

  // Produced in S0
  val vaddr    = UInt(vaddrWidth.W)
  val is128Req = Bool()

  // Produced in S1
  val paddr   = UInt(paddrWidth.W)
  val tlbMiss = Bool()
}

class LoadUnitS0IO extends MemBundle {
  val issue     = Flipped(Decoupled(new IssueToLoadIO))
  val dtlbReq   = Valid(new DTLBReq)
  val dcacheReq = Decoupled(new DCacheWordReq)
  val dcachePC  = Output(UInt(PCWidth.W))
  val out       = Valid(new LoadUnitStageBundle)
}

class LoadUnitS1IO extends MemBundle {
  val in          = Flipped(Valid(new LoadUnitStageBundle))
  val dtlbResp    = Input(new DTLBResp)
  val dcachePaddr = Output(UInt(paddrWidth.W))
  val dcacheKill  = Output(Bool())
  val out         = Valid(new LoadUnitStageBundle)
}

class LoadUnitS2IO extends MemBundle {
  val in         = Flipped(Valid(new LoadUnitStageBundle))
  val dcacheKill = Output(Bool())
  val dcacheResp = Flipped(Decoupled(new DCacheWordResp))
  val wb         = Decoupled(new LoadToWBIO)
}
