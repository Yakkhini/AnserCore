/* Shadow LQ/SQ allocation (design section 5.4). Dispatch is the last in-order stage, so allocate lqIdx/sqIdx in
 * program order and track free counts locally. Return indices in the same cycle without a combinational path to
 * LSQ. MemBlock cancellation counts restore pointers through the t1/t2/t3 chain after redirect; enqueue requests
 * to LSQ are registered. Loads use one LQ entry, stores one SQ entry and AMOs one of each.
 */
package ansercore.backend.dispatch

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.rename.AnsRenameRedirect

class AnsLsqEnqCtrlIO(val params: BundleParams = BundleParams()) extends Bundle {
  val redirect = Input(Valid(new AnsRenameRedirect(params)))
  val fromMem  = Input(new AnsMemToDispatchBundle(params))

  /** Dispatch drives needAlloc/req/iqAccept and receives canAccept/resp. */
  val enq = new AnsLsqEnqIO(params)

  /** Registered requests sent to LSQ. */
  val toLsq = Output(new AnsLsqEnqOut(params))

  val lqFreeCount = Output(UInt(log2Up(AnsDispatchParams.lqEntries + 1).W))
  val sqFreeCount = Output(UInt(log2Up(AnsDispatchParams.sqEntries + 1).W))
}

class AnsLsqEnqCtrl(val params: BundleParams = BundleParams()) extends Module {
  val width      = params.renameWidth
  val ptrWidth   = params.queueIndexWidth
  val allocWidth = log2Up(width + 1)

  val io = IO(new AnsLsqEnqCtrlIO(params))

  val lqPtr     = RegInit(0.U(ptrWidth.W))
  val sqPtr     = RegInit(0.U(ptrWidth.W))
  val lqCounter = RegInit(AnsDispatchParams.lqEntries.U(log2Up(AnsDispatchParams.lqEntries + 1).W))
  val sqCounter = RegInit(AnsDispatchParams.sqEntries.U(log2Up(AnsDispatchParams.sqEntries + 1).W))
  val canAccept = RegInit(false.B)

  val needLQ = VecInit(io.enq.req.map { r =>
    r.valid && r.bits.allocate(0)
  })
  val needSQ = VecInit(io.enq.req.map { r =>
    r.valid && r.bits.allocate(1)
  })

  val lqCum = Wire(Vec(width + 1, UInt(allocWidth.W)))
  val sqCum = Wire(Vec(width + 1, UInt(allocWidth.W)))
  lqCum(0) := 0.U
  sqCum(0) := 0.U
  for (i <- 0 until width) {
    lqCum(i + 1) := lqCum(i) + needLQ(i).asUInt
    sqCum(i + 1) := sqCum(i) + needSQ(i).asUInt
  }

  // Count only the accepted IQ prefix, stopping at the first unaccepted lane.
  val blockVec   = io.enq.iqAccept.map(!_) :+ true.B
  val lqAllocNum = PriorityMux(blockVec, lqCum)
  val sqAllocNum = PriorityMux(blockVec, sqCum)

  io.lqFreeCount := lqCounter
  io.sqFreeCount := sqCounter

  val t1Redirect = RegNext(io.redirect.valid, false.B)
  val t2Redirect = RegNext(t1Redirect, false.B)
  val t2Update   = t2Redirect && !VecInit(io.enq.needAlloc.map(_.orR)).asUInt.orR
  val t3Update   = RegNext(t2Update, false.B)
  val t3LqCancel = RegEnable(io.fromMem.lqCancelCnt, t2Update)
  val t3SqCancel = RegEnable(io.fromMem.sqCancelCnt, t2Update)

  when(t3Update) {
    lqPtr     := lqPtr - t3LqCancel
    lqCounter := lqCounter + io.fromMem.lcommit + t3LqCancel
    sqPtr     := sqPtr - t3SqCancel
    sqCounter := sqCounter + io.fromMem.scommit + t3SqCancel
  }.elsewhen(!io.redirect.valid && canAccept) {
    lqPtr     := lqPtr + lqAllocNum
    lqCounter := lqCounter + io.fromMem.lcommit - lqAllocNum
    sqPtr     := sqPtr + sqAllocNum
    sqCounter := sqCounter + io.fromMem.scommit - sqAllocNum
  }.otherwise {
    lqCounter := lqCounter + io.fromMem.lcommit
    sqCounter := sqCounter + io.fromMem.scommit
  }

  val lqCanAccept = lqCounter >= lqAllocNum
  val sqCanAccept = sqCounter >= sqAllocNum
  canAccept        := lqCanAccept && sqCanAccept && !t2Update
  io.enq.canAccept := canAccept

  for ((resp, i) <- io.enq.resp.zipWithIndex) {
    resp.lqIdx := lqPtr + lqCum(i)
    resp.sqIdx := sqPtr + sqCum(i)
  }

  // Registered enqueue requests to LSQ.
  for (i <- 0 until width) {
    val doEnq = io.enq.req(i).valid && io.enq.iqAccept(i) && !io.redirect.valid && canAccept
    val bits  = Wire(new AnsLsqAllocation(params))
    io.enq.req(i).bits.elements.foreach { case (name, value) => bits.elements(name) := value }
    bits.lqIdx := io.enq.resp(i).lqIdx
    bits.sqIdx            := io.enq.resp(i).sqIdx
    io.toLsq.req(i).valid := RegNext(doEnq, false.B)
    io.toLsq.req(i).bits  := RegEnable(bits, doEnq)
  }
}
