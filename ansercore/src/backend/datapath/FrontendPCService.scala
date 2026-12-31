// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.datapath

import ansercore.backend.{Address, BackendParameters}

import ansercore.frontend.ftq.FTQPtr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._
import ansercore.frontend._
import ansercore.frontend.ftq.FTQPosition
import ansercore.backend.rename.RenameRedirect
import ansercore.backend.issue.IssueUtils
import ansercore.backend.rob.{ROBParams, ROBPtr}

/** Increment a byte address by one halfword or word without a variable addend. */
private[backend] object PCStep {
  def by(pc: UInt, bytes: Int): UInt          = {
    require(bytes == 2 || bytes == 4)
    val lo   = log2Ceil(bytes)
    val bits = pc.asBools
    VecInit(bits.indices.map { i =>
      if (i < lo) bits(i)
      else if (i == lo) !bits(i)
      else bits(i) ^ pc(i - 1, lo).andR
    }).asUInt
  }
  def sequential(pc: UInt, isRVC: Bool): UInt = Mux(isRVC, by(pc, 2), by(pc, 4))
}

/** Registers direct FTQ responses; no FTQ contents or allocation state are stored here. */
class FrontendPCService(val params: BundleParams = BundleParams()) extends Module {
  require(params.pcWidth == 64 && params.xlen == 64)
  val io = IO(new Bundle {
    val fetchMode            = Input(UInt(4.W))
    val flush                = Input(Valid(new RenameRedirect(params)))
    val fetchFault           = Input(Valid(new FetchFaultTarget(params)))
    val predQuery            = Vec(BackendParameters.numPredQueryPorts, new FTQPredQueryIO)
    val read                 = Vec(3, new PCTargetReadPort(params))
    val bju                  = new BJUPCReadPort(params)
    val retire               = Input(Valid(new RetirePCQuery(params)))
    val debugRead            = Input(Valid(new FTQPosition))
    val debugPC              = Output(UInt(params.pcWidth.W))
    val response             = Output(Valid(UInt(params.pcWidth.W)))
    val responseFault        = Output(UInt(6.W))
    val responseIsSequential = Output(Bool())
    val xretTarget           = Input(Valid(new XRETTarget(params)))
    val xretTargetConsumed   = Output(Valid(UInt(params.robIndexWidth.W)))
  })

  def bytePC(half: UInt): UInt                                                     = Address.frontendPC(half, io.fetchMode)
  def request(port: Int, ptr: FTQPtr, offset: UInt, valid: Bool): FTQPredQueryResp = {
    val held     = RegInit(0.U.asTypeOf(new FTQPosition))
    val position = Wire(new FTQPosition)
    position.ptr           := ptr
    position.offset        := offset
    when(valid) {
      held := position
      assert(offset < params.predictWidth.U, "FTQ query offset is outside the fetch block")
    }
    io.predQuery(port).req := Mux(valid, position, held)
    io.predQuery(port).resp
  }

  io.read.zipWithIndex.foreach { case (r, port) =>
    val prediction = request(port, r.ftqPtr, r.ftqOffset, r.valid)
    r.pc := RegEnable(bytePC(prediction.cfiPC), r.valid)
  }
  val b   = io.bju
  val bp  = request(3, b.ftqPtr, b.ftqOffset, b.valid)
  val bpc = bytePC(bp.cfiPC)
  b.pc             := RegEnable(bpc, b.valid)
  b.predictedTaken := RegEnable(bp.taken, b.valid)
  b.predictedNext  := RegEnable(Mux(bp.taken, bytePC(bp.target), PCStep.sequential(bpc, b.isRVC)), b.valid)

  val q             = io.retire.bits
  val debug         = io.debugRead.bits
  val queryPtr      = Mux(io.retire.valid, q.ftqPtr, debug.ptr)
  val queryOffset   = Mux(io.retire.valid, q.ftqOffset, debug.offset)
  val rp            = request(4, queryPtr, queryOffset, io.retire.valid || io.debugRead.valid)
  val pc            = bytePC(rp.cfiPC)
  val target        = bytePC(rp.target)
  val plus2         = PCStep.by(pc, 2)
  val plus4         = PCStep.by(pc, 4)
  val next          = Mux(rp.taken, target, Mux(q.isRVC, plus2, plus4))
  val xretHit       = io.xretTarget.valid && io.xretTarget.bits.robIdx === q.robIdx && q.successor
  val faultValid    = RegInit(false.B)
  val faultTarget   = Reg(new FetchFaultTarget(params))
  val faultKilled   = faultValid && IssueUtils.flushByIndex(faultTarget.robIdx, io.flush)
  val faultHit      = faultValid && !faultKilled && q.successor && faultTarget.robIdx === q.robIdx
  val faultConsumed = io.retire.valid && faultHit
  when(faultKilled || faultConsumed)(faultValid := false.B)
  val faultArrives  = io.fetchFault.valid && !IssueUtils.flushByIndex(io.fetchFault.bits.robIdx, io.flush)
  val robParams     = ROBParams.from(params)
  val incomingOlder = ROBPtr
    .fromUInt(io.fetchFault.bits.robIdx, robParams)
    .isBefore(ROBPtr.fromUInt(faultTarget.robIdx, robParams))
  when(faultArrives && (!faultValid || faultKilled || faultConsumed || incomingOlder)) {
    faultValid  := true.B
    faultTarget := io.fetchFault.bits
  }
  // Only the oldest target fault can reach retirement; its trap flushes all younger targets.
  val answer        = Mux(q.successor, Mux(faultHit, faultTarget.target, Mux(xretHit, io.xretTarget.bits.target, next)), pc)
  def check(address: UInt): UInt = Address.fetchFault(address, io.fetchMode)
  val nextFault                  = Mux(rp.taken, check(target), Mux(q.isRVC, check(plus2), check(plus4)))
  val successorFault             = Mux(xretHit, check(io.xretTarget.bits.target), nextFault)
  val answerFault                = Mux(faultHit, faultTarget.cause, Mux(q.successor, successorFault, 0.U))
  when(io.retire.valid && q.successor && !faultHit) {
    assert(answerFault === check(answer), "retirement target and fetch fault selected different sources")
  }
  io.response.valid := RegNext(io.retire.valid, false.B)
  io.response.bits := RegEnable(answer, io.retire.valid)
  io.responseFault := RegEnable(answerFault, 0.U, io.retire.valid)
  io.responseIsSequential := RegEnable(q.successor && !faultHit && !xretHit && !rp.taken, io.retire.valid)
  io.debugPC := pc
  io.xretTargetConsumed.valid := io.retire.valid && xretHit
  io.xretTargetConsumed.bits := q.robIdx
}
