// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.probequeue

import chisel3._
import chisel3.util._
import anserl2.compactchi._

import ansercore.Parameters
import ansercore.cache.dcache.DCacheModule
import ansercore.cache.dcache.mainpipe.MainPipeReq

class ProbeQueue(implicit p: Parameters) extends DCacheModule {
  require(NumProbeEntries == 16)
  require(BlockOffsetBits >= SnoopOffsetBits)
  require(chi.snpOpcodeBits == 2)

  val io = IO(new ProbeQueueIO)

  val entries  = RegInit(VecInit(Seq.fill(NumProbeEntries) {
    0.U.asTypeOf(new ProbeEntry)
  }))
  val outValid = RegInit(false.B)
  val outIdx   = RegInit(0.U(ProbeIdBits.W))
  val outBits  = RegInit(0.U.asTypeOf(new MainPipeReq))
  val pause    = RegNext(io.updateResvSet, false.B)
  // Block issue to MainPipe on the update cycle and for one more cycle.
  val stop     = io.updateResvSet || pause

  val locked     = io.lrscLockedBlock.valid
  val lockedLine = lineAddr(io.lrscLockedBlock.bits)

  def sameLine(addr: UInt): Bool =
    locked && lineAddr(addr) === lockedLine

  def heldByMiss(addr: UInt, alias: UInt, opcode: UInt): Bool = {
    val drop = opcode === CompactCHIOpcode.Snp.SnpMakeInvalid
    val hit  = io.missHold.map { h =>
      h.valid && lineAddr(h.bits.addr) === lineAddr(addr) && h.bits.alias === alias
    }
    !drop && hit.reduce(_ || _)
  }

  val sameNow  = outValid && sameLine(outBits.addr)
  val missNow  = outValid && heldByMiss(outBits.addr, outBits.tagAlias, outBits.probeOp)
  // If a latched request becomes ineligible, return it to pending so another address can issue.
  val pullBack = sameNow || missNow
  io.pipeReq.valid := outValid && !stop && !sameNow && !missNow
  io.pipeReq.bits  := outBits
  val fire = io.pipeReq.fire

  val eligible    = Wire(Vec(NumProbeEntries, Bool()))
  for (i <- 0 until NumProbeEntries) {
    eligible(i) := entries(i).state === ProbeState.waitSend &&
      !sameLine(entries(i).addr) &&
      !heldByMiss(entries(i).addr, entries(i).tagAlias, entries(i).opcode)
  }
  val hasEligible = eligible.asUInt.orR
  val pick        = PriorityEncoder(eligible.asUInt)
  val slotFree    = !outValid || fire || pullBack
  val canPick     = slotFree && hasEligible

  val idle = VecInit(entries.map(_.state === ProbeState.idle))
  io.rxSnp.ready := idle.asUInt.orR
  val allocId  = PriorityEncoder(idle.asUInt)
  val snp      = io.rxSnp.bits
  val byteAddr = lineAddr(chiByteAddr(snp.addr))

  def toReq(e: ProbeEntry, idx: UInt): MainPipeReq = {
    val req = Wire(new MainPipeReq)
    req.cmd        := 0.U
    req.vaddr      := vaddrFromAlias(e.tagAlias, e.addr)
    req.addr       := e.addr
    req.tagAlias   := e.tagAlias
    req.id         := idx.pad(ReqIdWidth)
    req.missId     := 0.U
    req.pc         := 0.U
    req.wordIdx    := 0.U
    req.amoData    := 0.U
    req.amoMask    := 0.U
    req.amoCmp     := 0.U
    req.probeOp    := e.opcode
    req.needData   := false.B
    req.snpTxnId   := e.snpTxnId
    req.replaceWay := 0.U
    req
  }

  for (i <- 0 until NumProbeEntries) {
    val idx = i.U
    when(io.rxSnp.fire && allocId === idx) {
      entries(i).state    := ProbeState.waitSend
      entries(i).addr     := byteAddr
      entries(i).tagAlias := snp.tagAlias
      entries(i).opcode   := snp.opcode
      entries(i).snpTxnId := snp.txnID
    }
    when(pullBack && outIdx === idx) {
      entries(i).state := ProbeState.waitSend
    }
    when(fire && outIdx === idx) {
      entries(i).state := ProbeState.idle
    }
    when(canPick && pick === idx) {
      entries(i).state := ProbeState.held
    }
  }

  when(canPick) {
    outValid := true.B
    outIdx   := pick
    outBits  := toReq(entries(pick), pick)
  }.elsewhen(fire || pullBack) {
    outValid := false.B
  }

  // MainPipe sends the data and response to WriteBackQueue. No need to wait for S3 here.
  for (i <- 0 until NumProbeEntries) {
    val makeInv = entries(i).opcode === CompactCHIOpcode.Snp.SnpMakeInvalid
    io.dropLine(i).valid      := entries(i).state =/= ProbeState.idle && makeInv
    io.dropLine(i).bits.addr  := entries(i).addr
    io.dropLine(i).bits.alias := entries(i).tagAlias
  }

  io.probeResp.ready := true.B
  val busy = entries.map(_.state =/= ProbeState.idle).reduce(_ || _) || outValid
  io.wfi.safe := !busy

  val live  = VecInit(entries.map(_.state =/= ProbeState.idle))
  val clash = VecInit((0 until NumProbeEntries).map { i =>
    live(i) && lineAddr(entries(i).addr) === byteAddr
  }).asUInt.orR

  assert(PopCount(entries.map(_.state === ProbeState.held)) <= 1.U, "probe queue holds one selected entry")
  assert(!outValid || entries(outIdx).state === ProbeState.held, "latched snoop must stay in its entry")
  assert(!fire || !pullBack, "an accepted snoop is not pulled back")
  assert(!io.rxSnp.fire || entries(allocId).state === ProbeState.idle, "snoop allocate must use an idle entry")
  assert(!io.rxSnp.fire || !clash, "second snoop to a line still in ProbeQueue")
  assert(!(fire && io.rxSnp.fire && allocId === outIdx), "a just accepted snoop cannot be reused in the same cycle")
  assert(!io.pipeReq.valid || outBits.addr(BlockOffsetBits - 1, 0) === 0.U, "snoop address must be line aligned")
  assert(
    !io.pipeReq.valid || !heldByMiss(outBits.addr, outBits.tagAlias, outBits.probeOp),
    "snoop must wait until the matching MSHR is released",
  )
  assert(!io.pipeReq.valid || !io.pipeReq.bits.needData, "compact chi snoop has no needData")
  assert(!io.pipeReq.valid || io.pipeReq.bits.id === outIdx, "pipe request id is the probe entry index")
  assert(
    !io.probeResp.fire || io.probeResp.bits.id < NumProbeEntries.U(ReqIdWidth.W),
    "probe response id must be a probe entry",
  )
}
