/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.chi

import chisel3._
import chisel3.util._
import anserl2._

/** CoupledL2 kunminghu-v2@101b795, with local TaskBundle/port mappings. SPEC: IHI0050E.b §13.10.17: REQ opcode is
  * carried without protocol translation here.
  */
class TXREQ(d: ChiParams, p: CacheParams) extends Module {
  private val mshrsAll = p.mshrCount
  val io               = IO(new Bundle() {
    val pipeReq = Flipped(DecoupledIO(new TaskBundle(p)))
    val mshrReq = Flipped(DecoupledIO(new TaskBundle(p)))
    val out     = DecoupledIO(new CHIREQ(d))

    val pipeStatusVec = Flipped(Vec(5, ValidIO(new PipeStatusWithCCHI(p))))
    val toReqArb      = Output(new TXBlockBundle)

    val sliceId    = Input(UInt(p.sliceBits.W))
    val l2NodeId   = Input(UInt(d.nodeIdBits.W))
    val homeNodeId = Input(UInt(d.nodeIdBits.W))
    val queued     = Output(UInt(Widths.index(p.mshrCount + 1).W))
    val block      = Output(Bool())
  })

  assert(!io.pipeReq.valid || io.pipeReq.ready, "TXREQ should always be ready for pipeline req")

  // TODO: an mshrsAll-entry queue is too much, evaluate for a proper size later
  val queue = Module(new Queue(new CHIREQ(d), entries = mshrsAll, flow = false))

  // Back pressure logic from TXREQ
  val queueCnt = queue.io.count
  io.queued := queueCnt
  // TODO: this may be imprecise, review this later
  val pipeStatus_s1_s5 = io.pipeStatusVec
  val pipeStatus_s2_s5 = pipeStatus_s1_s5.tail
  val pipeStatus_s1    = pipeStatus_s1_s5.head
  val pipeStatus_s2    = pipeStatus_s1_s5(1)
  val s2ReturnCredit   =
    pipeStatus_s2.valid && !(pipeStatus_s2.bits.mshrTask && pipeStatus_s2.bits.txTarget(TxTarget.ChiReq))
  // inflightCnt equals the number of reqs on s2~s5 that may flow into TXREQ soon, plus queueCnt.
  // The calculation of inflightCnt might be imprecise and leads to false positive back pressue.
  val inflightCnt      =
    PopCount(Cat(pipeStatus_s2_s5.map(s => s.valid && s.bits.mshrTask && s.bits.txTarget(TxTarget.ChiReq)))) +
//    pipeStatus_s1.valid.asUInt +
      1.U - s2ReturnCredit.asUInt + // Fix Timing: always take credit and s2 return if not take
      queueCnt

  assert(inflightCnt <= mshrsAll.U, "in-flight overflow at TXREQ")

  val noSpace = inflightCnt >= mshrsAll.U

  io.toReqArb.blockMSHRReqEntrance := noSpace
  io.block                         := noSpace

  queue.io.enq.valid := io.pipeReq.valid || io.mshrReq.valid && !noSpace
  queue.io.enq.bits  := Mux(io.pipeReq.valid, toCHIREQ(io.pipeReq.bits), toCHIREQ(io.mshrReq.bits))

  io.pipeReq.ready := true.B
  io.mshrReq.ready := !io.pipeReq.valid && !noSpace

  // Decoupled2LCredit(queue.io.deq, io.out)
  io.out            <> queue.io.deq
  io.out.bits.tgtID := Sam.lookup(d.sam, io.out.bits.addr, io.homeNodeId)
  io.out.bits.size  := p.lineOffsetBits.U // TODO
  io.out.bits.addr  := restoreAddressUInt(queue.io.deq.bits.addr, io.sliceId)

  // Address carried into the reference FIFO omits the Slice selector.
  private def restoreAddressUInt(addr: UInt, sliceId: UInt): UInt =
    Cat(addr(d.addrBits - p.sliceBits - 1, p.lineOffsetBits), sliceId, addr(p.lineOffsetBits - 1, 0))

  private def toCHIREQ(task: TaskBundle): CHIREQ = {
    val req = WireInit(0.U.asTypeOf(new CHIREQ(d)))
    req.addr              := Cat(task.tag, task.set, 0.U(p.lineOffsetBits.W))
    req.srcID             := io.l2NodeId
    req.txnID             := task.txnID
    req.opcode            := task.chiOpcode(d.reqOpcodeBits - 1, 0)
    req.likelyshared      := task.likelyShared
    req.allowRetry        := task.allowRetry
    req.pCrdType          := task.pCrdType
    req.memAttr.allocate  := task.memAttr(3)
    req.memAttr.cacheable := task.memAttr(2)
    req.memAttr.device    := task.memAttr(1)
    req.memAttr.ewa       := task.memAttr(0)
    req.snpAttr           := true.B
    req.expCompAck        := task.expCompAck
    req.traceTag          := task.traceTag
    req
  }
}
