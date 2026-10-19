// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Shadow LQ/SQ allocation (design section 5.4). Dispatch is the last in-order stage, so allocate lqIdx/sqIdx in
 * program order and track free counts locally. Return indices in the same cycle without a combinational path to
 * LSQ. MemBlock cancellation counts restore pointers through the t1/t2/t3 chain after redirect; enqueue requests
 * to LSQ are registered. Loads use one LQ entry, stores one SQ entry and AMOs one of each.
 */
package ansercore.backend.dispatch

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.rename.RenameRedirect

class LsqEnqCtrlIO(val params: BundleParams = BundleParams()) extends Bundle {
  val redirect = Input(Valid(new RenameRedirect(params)))
  val fromMem  = Input(new MemToDispatchBundle(params))

  /** Dispatch drives req/iqAccept and receives canAccept/resp. */
  val enq = new LsqEnqIO(params)

  /** Registered requests sent to LSQ. */
  val toLsq = Output(new LsqEnqOut(params))

  val lqFreeCount = Output(UInt(log2Up(DispatchParams.lqEntries + 1).W))
  val sqFreeCount = Output(UInt(log2Up(DispatchParams.sqEntries + 1).W))
}

class LsqEnqCtrl(val params: BundleParams = BundleParams()) extends Module {
  val width    = params.renameWidth
  val ptrWidth = params.queueIndexWidth

  val io = IO(new LsqEnqCtrlIO(params))

  val lqPtr     = RegInit(0.U(ptrWidth.W))
  val sqPtr     = RegInit(0.U(ptrWidth.W))
  val lqCounter = RegInit(DispatchParams.lqEntries.U(log2Up(DispatchParams.lqEntries + 1).W))
  val sqCounter = RegInit(DispatchParams.sqEntries.U(log2Up(DispatchParams.sqEntries + 1).W))
  val canAccept = RegInit(false.B)

  val needLQ = VecInit(io.enq.req.map { r =>
    r.valid && r.bits.allocate(0)
  })
  val needSQ = VecInit(io.enq.req.map { r =>
    r.valid && r.bits.allocate(1)
  })

  // Port allocation is a prefix. Candidate offsets can therefore be
  // computed from request types independently of the final admission grant.
  val accepted                            = io.enq.iqAccept
  val stop                                = PriorityEncoderOH(VecInit(accepted.map(!_) :+ true.B).asUInt)
  def offsets(need: Vec[Bool]): Seq[UInt] = (0 to width).map(i => PopCount(need.take(i)))
  val lqCum                               = offsets(needLQ)
  val sqCum                               = offsets(needSQ)
  val lqAllocNum                          = Mux1H(stop, lqCum)
  val sqAllocNum                          = Mux1H(stop, sqCum)
  val acceptedMem                         = io.enq.req.zip(accepted).map { case (r, ok) => r.valid && ok }
  for (i <- 1 until width) {
    when(acceptedMem(i)) {
      assert(accepted.take(i).reduce(_ && _), "LSQ allocation skipped a blocked dispatch lane")
    }
  }
  io.lqFreeCount := lqCounter
  io.sqFreeCount := sqCounter

  val t1Redirect = RegNext(io.redirect.valid, false.B)
  val t2Redirect = RegNext(t1Redirect, false.B)
  val t2Update   = t2Redirect && !VecInit(acceptedMem).asUInt.orR
  val t3Update   = RegNext(t2Update, false.B)
  val t3LqCancel = RegEnable(io.fromMem.lqCancelCnt, t2Update)
  val t3SqCancel = RegEnable(io.fromMem.sqCancelCnt, t2Update)

  when(t3Update) {
    lqPtr     := lqPtr - t3LqCancel
    lqCounter := lqCounter + io.fromMem.lcommit + t3LqCancel
    sqPtr     := sqPtr - t3SqCancel
    sqCounter := sqCounter + io.fromMem.scommit + t3SqCancel
  }.elsewhen(!io.redirect.valid && canAccept) {
    lqPtr     := Mux1H(stop, lqCum.map(offset => lqPtr + offset))
    lqCounter := Mux1H(stop, lqCum.map(offset => lqCounter + io.fromMem.lcommit - offset))
    sqPtr     := Mux1H(stop, sqCum.map(offset => sqPtr + offset))
    sqCounter := Mux1H(stop, sqCum.map(offset => sqCounter + io.fromMem.scommit - offset))
  }.otherwise {
    lqCounter := lqCounter + io.fromMem.lcommit
    sqCounter := sqCounter + io.fromMem.scommit
  }

  // Prepare room for each possible prefix before Dispatch grants arrive.
  val fits   = lqCum.zip(sqCum).map { case (loads, stores) =>
    lqCounter >= loads && sqCounter >= stores
  }
  val enough = Mux1H(stop, fits)
  assert(
    enough === (lqCounter >= lqAllocNum && sqCounter >= sqAllocNum),
    "LSQ credit selection disagrees with prefix demand",
  )
  canAccept        := enough && !t2Update
  io.enq.canAccept := canAccept

  for ((resp, i) <- io.enq.resp.zipWithIndex) {
    resp.lqIdx := lqPtr + lqCum(i)
    resp.sqIdx := sqPtr + sqCum(i)
  }

  // Registered enqueue requests to LSQ.
  for (i <- 0 until width) {
    val doEnq = io.enq.req(i).valid && io.enq.iqAccept(i) && !io.redirect.valid && canAccept
    val bits  = Wire(new LsqAllocation(params))
    io.enq.req(i).bits.elements.foreach { case (name, value) => bits.elements(name) := value }
    bits.lqIdx := io.enq.resp(i).lqIdx
    bits.sqIdx            := io.enq.resp(i).sqIdx
    io.toLsq.req(i).valid := RegNext(doEnq, false.B)
    io.toLsq.req(i).bits  := RegEnable(bits, doEnq)
  }
}
