/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.chi

import chisel3._
import chisel3.util._
import anserl2._

class TXRSPBlockBundle extends TXBlockBundle {
  val blockSnpReqEntrance = Bool()

  override def apply() = 0.U.asTypeOf(this)
}

/** CoupledL2 kunminghu-v2@101b795; local type/port/ID mappings only. SPEC: IHI0050E.b §13.10.17: RSP opcodes; physical
  * credits are owned by LinkMonitor.
  */
class TXRSP(val d: ChiParams, p: CacheParams) extends Module {
  // Map reference transmit capacity to the existing AnserL2 queue capacity.
  private val mshrsAll = math.max(4, p.mshrCount)
  val io               = IO(new Bundle() {
    // val in = Flipped(DecoupledIO(new TaskBundle(p)))
    val pipeRsp = Flipped(DecoupledIO(new TaskBundle(p)))
    val mshrRsp = Flipped(DecoupledIO(new CHIRSP(d)))
    val out     = DecoupledIO(new CHIRSP(d))

    val pipeStatusVec = Flipped(Vec(5, ValidIO(new PipeStatusWithCCHI(p))))
    val toReqArb      = Output(new TXRSPBlockBundle)
    val l2NodeId      = Input(UInt(d.nodeIdBits.W))
    val queued        = Output(UInt(Widths.index(mshrsAll + 1).W))
    val block         = Output(Bool())
  })

  assert(!io.pipeRsp.valid || io.pipeRsp.bits.toTXRSP, "txChannel is wrong for TXRSP")
  assert(io.pipeRsp.ready, "TXRSP should never be full")

  // TODO: an mshrsAll-entry queue is too much, evaluate for a proper size later
  val queue = Module(new Queue(new CHIRSP(d), entries = mshrsAll, flow = false))

  // Back pressure logic from TXRSP
  val queueCnt = queue.io.count
  io.queued := queueCnt
  // TODO: this may be imprecise, review this later
  val pipeStatus_s1_s5 = io.pipeStatusVec
  val pipeStatus_s1_s2 = pipeStatus_s1_s5.take(2)
  val pipeStatus_s2    = pipeStatus_s1_s2.tail
  val pipeStatus_s3_s5 = pipeStatus_s1_s5.drop(2)
  // inflightCnt equals the number of reqs on s2~s5 that may flow into TXRSP soon, plus queueCnt.
  // The calculation of inflightCnt might be imprecise and leads to false positive back pressue.
  val inflightCnt      = PopCount(
    Cat(
      pipeStatus_s3_s5.map(s =>
        s.valid && s.bits.txTarget(
          TxTarget.ChiRsp
        ) && ((s.bits.channel === TaskChannel.Snp && !s.bits.mshrTask) || s.bits.mshrTask)
      )
    )
  ) +
    PopCount(
      Cat(
        pipeStatus_s2.map(s =>
          s.valid && Mux(
            s.bits.mshrTask,
            s.bits.txTarget(TxTarget.ChiRsp),
            s.bits.channel === TaskChannel.Snp && !s.bits.mshrTask,
          )
        )
      )
    ) +
    queueCnt

  assert(inflightCnt <= mshrsAll.U, "in-flight overflow at TXRSP")

  val noSpaceForSinkBReq = inflightCnt >= mshrsAll.U
  val noSpaceForMSHRReq  = inflightCnt >= (mshrsAll - 2).U

  io.toReqArb.blockSnpReqEntrance  := noSpaceForSinkBReq
  io.toReqArb.blockMSHRReqEntrance := noSpaceForMSHRReq
  io.block                         := noSpaceForMSHRReq

  io.out.valid       := queue.io.deq.valid
  io.out.bits        := queue.io.deq.bits
  queue.io.deq.ready := io.out.ready

  queue.io.enq.valid := io.pipeRsp.valid || io.mshrRsp.valid && !noSpaceForSinkBReq && !noSpaceForMSHRReq
  queue.io.enq.bits  := Mux(io.pipeRsp.valid, toCHIRSPBundle(io.pipeRsp.bits), io.mshrRsp.bits)

  io.pipeRsp.ready := true.B
  io.mshrRsp.ready := !io.pipeRsp.valid && !noSpaceForSinkBReq && !noSpaceForMSHRReq

  def toCHIRSPBundle(task: TaskBundle): CHIRSP = {
    val rsp = WireInit(0.U.asTypeOf(new CHIRSP(d)))
    rsp.tgtID    := task.srcID
    rsp.srcID    := io.l2NodeId
    rsp.txnID    := task.txnID
    rsp.dbID     := task.dbID
    rsp.pCrdType := task.pCrdType
    rsp.opcode   := task.chiOpcode(d.rspOpcodeBits - 1, 0)
    rsp.resp     := task.resp
    rsp.fwdState := task.fwdState
    rsp.traceTag := task.traceTag
    rsp.respErr  := Mux(task.denied, RespErrEncodings.NDERR, RespErrEncodings.OK)
    // TODO: Finish this
    rsp
  }
}
