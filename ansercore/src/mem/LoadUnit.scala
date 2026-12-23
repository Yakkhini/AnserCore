// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem

import chisel3._
import chisel3.util.{Decoupled, RegEnable, Valid}

import ansercore.cache.dcache.{DCacheWordReq, DCacheWordResp}
import ansercore.mmu.l1tlb.{DTLBReq, DTLBResp}

/** Handle Load Instruction
  *
  * Generate address by input operands, translate virtual address to physical address, and access memory to get data.
  *
  * ==Submodules==
  *
  * In Load Unit every stage in pipeline wrapped into a independent submodule for better verification and debugging.
  *
  *   - [[LoadUnitS0]]: Generate address then send request to MMU L1 TLB and VIPT DCache
  *   - [[LoadUnitS1]]: Get physical address from TLB response and send to DCache
  *   - [[LoadUnitS2]]: Get data from DCache response then send to backend module
  *
  * ==Interface==
  *
  * ==Transactions==
  *
  * ==Pipeline Design==
  *
  * ==State Machine==
  */
class LoadUnit extends MemModule {
  val io = IO(new LoadUnitIO)

  val s0 = Module(new LoadUnitS0)
  val s1 = Module(new LoadUnitS1)
  val s2 = Module(new LoadUnitS2)

  // S0 connections
  s0.io.issue        <> io.issue
  io.dtlb.req        <> s0.io.dtlbReq
  io.dcache.req      <> s0.io.dcacheReq
  io.dcache.s0_pc    := s0.io.dcachePC
  io.dcache.is128Req := false.B // TODO: connect when unaligned 128-bit load is supported

  // S0 -> S1 pipeline register
  s1.io.in.valid := RegNext(s0.io.out.valid, false.B)
  s1.io.in.bits  := RegEnable(s0.io.out.bits, s0.io.out.valid)

  // S1 connections
  s1.io.dtlbResp     := io.dtlb.resp
  io.dcache.s1_paddr := s1.io.dcachePaddr
  io.dcache.s1_kill  := s1.io.dcacheKill

  // S1 -> S2 pipeline register
  s2.io.in.valid := RegNext(s1.io.out.valid, false.B)
  s2.io.in.bits  := RegEnable(s1.io.out.bits, s1.io.out.valid)

  // S2 connections
  io.dcache.s2_kill := s2.io.dcacheKill
  s2.io.dcacheResp  <> io.dcache.resp
  io.wb             <> s2.io.wb
}

class LoadUnitS0 extends MemModule {
  val io = IO(new LoadUnitS0IO)

  // TODO: implement S0 address generation and DTLB/DCache request logic
  io.issue.ready := false.B
  io.dtlbReq     := 0.U.asTypeOf(chiselTypeOf(io.dtlbReq))
  io.dcacheReq.noenq()
  io.dcachePC    := 0.U
  io.out         := 0.U.asTypeOf(chiselTypeOf(io.out))
}

class LoadUnitS1 extends MemModule {
  val io = IO(new LoadUnitS1IO)

  // TODO: implement S1 TLB response handling and DCache physical address / kill logic
  io.dcachePaddr := 0.U
  io.dcacheKill  := false.B
  io.out         := 0.U.asTypeOf(chiselTypeOf(io.out))
}

class LoadUnitS2 extends MemModule {
  val io = IO(new LoadUnitS2IO)

  // TODO: implement S2 DCache response handling, data alignment/extension, and write-back logic
  io.dcacheKill       := false.B
  io.dcacheResp.ready := true.B
  io.wb.noenq()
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
