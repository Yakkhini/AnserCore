/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.prefetch

import anserl2.CacheParams
import anserl2.debug.ChiselDB
import chisel3._
import chisel3.util._

/** Physical teacher BOP, based on XSCache PBestOffsetPrefetch without optional student coverage or reference debug
  * dependencies. Physical requests never cross a page. Learning continues when external issue control is disabled. Once
  * offered, a request remains valid through control changes and stalls.
  */
class PBestOffsetPrefetch(
  p:      CacheParams   = CacheParams(),
  params: BOPParameters = BOPParameters.pbop,
) extends Module {
  require(!params.virtualTrain && p.lineOffsetBits == 6 && p.addrBits > 12)
  val io                 = IO(new Bundle {
    val enable          = Input(Bool())
    val degree          = Input(UInt(2.W))
    val delayCycles     = Input(UInt(log2Ceil(params.dQMaxLatency).W))
    val train           = Flipped(Decoupled(new PrefetchTrain(p)))
    val req             = Decoupled(new PrefetchRequest(p))
    val resp            = Flipped(Decoupled(new PrefetchResponse(p)))
    val offset          = Output(SInt(params.offsetBits.W))
    val disabled        = Output(Bool())
    val phaseEnd        = Output(Bool())
    val trainingDropped = Output(Bool())
    val busy            = Output(Bool())
  })
  val recent             = Module(new RecentRequestTable(p.addrBits, params))
  private val trainDb    = ChiselDB.createTable("L2PBOPTrain", new BOPTrainDbEntry(p), basicDB = true)
  private val issueDb    = ChiselDB.createTable("L2PBOPIssue", new BOPIssueDbEntry(p), basicDB = true)
  private val feedbackDb = ChiselDB.createTable("L2PBOPFeedback", new BOPFeedbackDbEntry(p), basicDB = true)
  val delay              = Module(new DelayQueue(p.addrBits, params))
  val score              = Module(new OffsetScoreTable(p.addrBits, params))
  recent.io.lookup     <> score.io.test
  score.io.result      <> recent.io.result
  recent.io.write      <> delay.io.out
  delay.io.delayCycles := io.delayCycles

  val stageValid = RegInit(false.B)
  val stage      = Reg(new PrefetchRequest(p))
  // One skid entry, matching the XSCache physical request boundary.
  val skid       = Module(new Queue(new PrefetchRequest(p), 1, pipe = false, flow = true))
  val stageReady = !stageValid || skid.io.enq.ready
  val eligible   = io.train.bits.demand && (!io.train.bits.hit || io.train.bits.prefetched)
  val address    = Cat(io.train.bits.address(p.addrBits - 1, 6), 0.U(6.W))
  val bytes      = (score.io.prefetchOffset.pad(p.addrBits) << 6).asUInt
  val predicted  = (address + bytes)(p.addrBits - 1, 0)
  val samePage   = address(p.addrBits - 1, 12) === predicted(p.addrBits - 1, 12)
  val issue      = io.enable && io.degree =/= 0.U && !score.io.prefetchDisable && samePage
  io.train.ready       := !eligible || (score.io.train.ready && stageReady)
  score.io.train.valid := io.train.valid && eligible && stageReady
  score.io.train.bits  := address
  delay.io.in.valid    := io.train.fire && eligible
  delay.io.in.bits     := address(p.addrBits - 1, 6)
  when(io.train.fire && eligible) {
    stageValid           := issue
    stage.address        := predicted
    stage.vaddr          := 0.U // Physical mode has no virtual translation claim.
    stage.unique         := io.train.bits.unique
    stage.source         := io.train.bits.source
    stage.prefetchSource := PrefetchSource.PBOP.U
    stage.traceTag       := io.train.bits.traceTag
  }.elsewhen(stageValid && skid.io.enq.ready) {
    stageValid := false.B
  }
  skid.io.enq.valid    := stageValid
  skid.io.enq.bits     := stage
  io.req               <> skid.io.deq
  // Feedback is terminal observability, as in the reference teacher path; it
  // must not add invented positive-hit bonuses to scoreTable.
  io.resp.ready        := true.B
  assert(
    !io.resp.valid || io.resp.bits.prefetchSource === PrefetchSource.PBOP.U,
    "PBOP feedback routed to the wrong generator",
  )
  val trainDbBits = Wire(new BOPTrainDbEntry(p))
  trainDbBits.address    := address
  trainDbBits.offset     := score.io.prefetchOffset
  trainDbBits.hit        := io.train.bits.hit
  trainDbBits.prefetched := io.train.bits.prefetched
  trainDbBits.phaseEnd   := score.io.phaseEnd
  trainDbBits.phaseScore := score.io.phaseScore
  trainDb.log(trainDbBits, io.train.fire && eligible, "PBestOffsetPrefetch.train", clock, reset)
  val issueDbBits = Wire(new BOPIssueDbEntry(p))
  issueDbBits.address   := io.req.bits.address
  issueDbBits.source    := io.req.bits.prefetchSource
  issueDbBits.uniqueReq := io.req.bits.unique
  issueDbBits.traceTag  := io.req.bits.traceTag
  issueDb.log(issueDbBits, io.req.fire, "PBestOffsetPrefetch.issue", clock, reset)
  val feedbackDbBits = Wire(new BOPFeedbackDbEntry(p))
  feedbackDbBits.address  := io.resp.bits.address
  feedbackDbBits.source   := io.resp.bits.prefetchSource
  feedbackDbBits.denied   := io.resp.bits.denied
  feedbackDbBits.traceTag := io.resp.bits.traceTag
  feedbackDb.log(feedbackDbBits, io.resp.fire, "PBestOffsetPrefetch.feedback", clock, reset)
  io.offset               := score.io.prefetchOffset
  io.disabled             := score.io.prefetchDisable
  io.phaseEnd             := score.io.phaseEnd
  io.trainingDropped      := delay.io.dropped
  io.busy                 := stageValid || skid.io.count =/= 0.U || delay.io.busy || recent.io.result.valid
}
