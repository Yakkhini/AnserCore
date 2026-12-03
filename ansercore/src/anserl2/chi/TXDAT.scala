/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.chi

import chisel3._
import chisel3.util._
import anserl2._
import anserl2.chi.CHICohStates._

/** CoupledL2 kunminghu-v2@101b795, with local types/ports and data-integrity fields. SPEC: IHI0050E.b §2.10.3: disabled
  * outbound bytes are zero, independently of the input's unused byte values; DataCheck covers the transmitted data.
  */
class TXDAT(val d: ChiParams, p: CacheParams) extends Module with HasCHIOpcodes {
  private val mshrsAll = math.max(4, p.mshrCount)
  require(p.beatCount == 2 && p.dataBits == d.dataBits)
  require(d.dataCheck.forall(_ == "oddparity"))
  val io               = IO(new Bundle() {
    val in  = Flipped(DecoupledIO(new TaskWithData(p)))
    val out = DecoupledIO(new CHIDAT(d))

    val pipeStatusVec = Flipped(Vec(5, ValidIO(new PipeStatusWithCCHI(p))))
    val toReqArb      = Output(new TXDATBlockBundle)
    val l2NodeId      = Input(UInt(d.nodeIdBits.W))
    val block         = Output(Bool())
    val queued        = Output(UInt(Widths.index(mshrsAll + 1).W))
  })

  assert(!io.in.valid || io.in.bits.task.toTXDAT, "txChannel is wrong for TXDAT")
  assert(!io.in.valid || io.in.ready, "TXDAT should never be full")
  require(p.beatBytes * 8 == DATA_WIDTH)

  // TODO: an mshrsAll-entry queue is too much, evaluate for a proper size later
  // Use customized SRAM: dual_port, max 256bits:
  val queue      = Module(new Queue(new TaskBundle(p), entries = mshrsAll, flow = true))
  val queueData0 = Module(new Queue(new TXDATBeat(p), entries = mshrsAll, flow = true))
  val queueData1 = Module(new Queue(new TXDATBeat(p), entries = mshrsAll, flow = true))
  queue.io.enq.valid := io.in.valid
  queue.io.enq.bits  := io.in.bits.task
  io.in.ready        := queue.io.enq.ready
  val enqData = io.in.bits.data.asTypeOf(Vec(p.beatCount, new TXDATBeat(p)))
  queueData0.io.enq.valid := io.in.valid
  queueData0.io.enq.bits  := enqData(0)
  queueData1.io.enq.valid := io.in.valid
  queueData1.io.enq.bits  := enqData(1)

  // Back pressure logic from TXDAT
  val queueCnt = queue.io.count
  io.queued := queueCnt
  // TODO: this may be imprecise, review this later
  val pipeStatus_s1_s5 = io.pipeStatusVec
  val pipeStatus_s1_s2 = pipeStatus_s1_s5.take(2)
  val pipeStatus_s2    = pipeStatus_s1_s2.tail
  val pipeStatus_s3_s5 = pipeStatus_s1_s5.drop(2)
  // inflightCnt equals the number of reqs on s2~s5 that may flow into TXDAT soon, plus queueCnt.
  // The calculation of inflightCnt might be imprecise and leads to false positive back pressue.
  val inflightCnt      = PopCount(
    Cat(
      pipeStatus_s3_s5.map(s =>
        s.valid && s.bits.txTarget(
          TxTarget.ChiDat
        ) && ((s.bits.channel === TaskChannel.Snp && !s.bits.mshrTask) || s.bits.mshrTask)
      )
    )
  ) +
    PopCount(
      Cat(
        pipeStatus_s2.map(s =>
          s.valid && Mux(
            s.bits.mshrTask,
            s.bits.txTarget(TxTarget.ChiDat),
            s.bits.channel === TaskChannel.Snp && !s.bits.mshrTask,
          )
        )
      )
    ) +
    queueCnt

  assert(inflightCnt <= mshrsAll.U, "in-flight overflow at TXDAT")

  val noSpaceForSinkBReq = inflightCnt >= mshrsAll.U
  val noSpaceForMSHRReq  = inflightCnt >= (mshrsAll - 2).U

  io.toReqArb.blockSnpReqEntrance  := noSpaceForSinkBReq
  io.toReqArb.blockMSHRReqEntrance := noSpaceForMSHRReq
  io.block                         := noSpaceForMSHRReq

  val beatValids = RegInit(VecInit(Seq.fill(p.beatCount)(false.B)))
  val taskValid  = beatValids.asUInt.orR
  val taskR      = RegInit(0.U.asTypeOf(new TaskWithData(p)))

  val dequeueReady = !taskValid // TODO: this may introduce bubble?
  queue.io.deq.ready      := dequeueReady
  queueData0.io.deq.ready := dequeueReady
  queueData1.io.deq.ready := dequeueReady
  when(queue.io.deq.fire) {
    beatValids.foreach(_ := true.B)
    taskR.task := queue.io.deq.bits
    taskR.data := Cat(queueData1.io.deq.bits.data, queueData0.io.deq.bits.data).asTypeOf(new DSBlock(p))
  }

  val data                 = taskR.data.data.asUInt
  val beatsOH              = beatValids.asUInt
  val (beat, next_beatsOH) = getBeat(data, beatsOH)

  io.out.valid        := taskValid
  io.out.bits         := toCHIDATBundle(taskR.task, beat, beatsOH)
  // for TXDAT, WriteBack & SnpX will not allow CompData with NDERR
  io.out.bits.respErr := Mux(taskR.task.corrupt, RespErrEncodings.DERR, RespErrEncodings.OK)

  when(io.out.fire) {
    beatValids := VecInit(next_beatsOH.asBools)
  }

  // Local implementation of the reference utility's lowest-valid-bit selection.
  private def ParallelPriorityMux(select: UInt, values: Seq[UInt]): UInt =
    Mux1H(PriorityEncoderOH(select).asBools, values)

  def getBeat(data: UInt, beatsOH: UInt): (UInt, UInt) = {
    // get one beat from data according to beatsOH
    require(data.getWidth == (p.lineBytes * 8))
    require(beatsOH.getWidth == p.beatCount)
    // next beat
    val next_beat    = ParallelPriorityMux(beatsOH, data.asTypeOf(Vec(p.beatCount, UInt((p.beatBytes * 8).W))))
    val selOH        = PriorityEncoderOH(beatsOH)
    // remaining beats that haven't been sent out
    val next_beatsOH = beatsOH & ~selOH
    (next_beat, next_beatsOH)
  }

  def deassertData(data: UInt, mask: UInt): UInt = {
    require(data.getWidth == mask.getWidth * 8)
    FillInterleaved(8, mask) & data
  }

  def toCHIDATBundle(task: TaskBundle, beat: UInt, beatsOH: UInt): CHIDAT = {
    val dat = WireInit(0.U.asTypeOf(new CHIDAT(d)))

    // width parameters and width check
    require(beat.getWidth == dat.data.getWidth)
    val beatOffsetWidth = log2Ceil(p.beatBytes)

    val deassertBE = task.chiOpcode === CopyBackWrData && task.resp === I ||
      task.chiOpcode === WriteDataCancel
    val be         = Fill(BE_WIDTH, !deassertBE)

    val data      = deassertData(beat, be)
    // The standalone profile implements odd parity; SECDED is outside scope.
    val dataCheck = if (d.dataCheck.isDefined) {
      VecInit((0 until DATACHECK_WIDTH).map(i => data(8 * (i + 1) - 1, 8 * i).xorR ^ true.B)).asUInt
    } else {
      0.U(DATACHECK_WIDTH.W)
    }

    dat.tgtID     := task.tgtID
    dat.srcID     := io.l2NodeId
    dat.txnID     := task.txnID
    dat.homeNID   := task.homeNID
    dat.dbID      := task.dbID
    dat.opcode    := task.chiOpcode
    // The CCID field must match the value of Addr[5:4] of the original request.
    dat.ccID      := task.off >> 4
    // The DataID field value must be set to Addr[5:4] because the DataID field represents Addr[5:4] of the lowest
    // addressed byte within the packet.
    // dat.dataID := ParallelPriorityMux(beatsOH.asBools.zipWithIndex.map(x => (x._1, (x._2 << beatOffsetWidth).U(5, 4))))
    dat.dataID    := ParallelPriorityMux(
      beatsOH,
      List.tabulate(p.beatCount)(i => (i << (beatOffsetWidth - 4)).U),
    )
    dat.be        := be
    dat.data      := data
    dat.resp      := task.resp
    // dat.fwdState := task.fwdState
    dat.setFwdState(task.fwdState)
    dat.traceTag  := task.traceTag
    // Optional reference fields are flat local CHIDAT ports.
    dat.dataCheck := dataCheck
    dat.poison    := (if (d.enablePoison) Fill(POISON_WIDTH, task.corrupt) else 0.U)

    dat
  }

}
class TXDATBeat(p: CacheParams) extends Bundle { val data = UInt(p.dataBits.W) }
