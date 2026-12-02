/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.prefetch

import anserl2.{CacheParams, ProtocolWidths}
import anserl2.debug.ChiselDB
import chisel3._
import chisel3.util._

/** Best-offset teacher with physical or virtual address training. Virtual cross-page predictions wait for an ordered
  * translation response.
  */
class PBestOffsetPrefetch(
  p:      CacheParams   = CacheParams(),
  params: BOPParameters = BOPParameters.pbop,
) extends Module {
  require(p.lineOffsetBits == 6 && p.addrBits > 12)
  private val addrBits   = if (params.virtualTrain) ProtocolWidths.vaddr else p.addrBits
  private val source     = if (params.virtualTrain) PrefetchSource.VBOP else PrefetchSource.PBOP
  private val traceName  = if (params.virtualTrain) "L2VBOP" else "L2PBOP"
  val io                 = IO(new Bundle {
    val enable          = Input(Bool())
    val degree          = Input(UInt(2.W))
    val delayCycles     = Input(UInt(log2Ceil(params.dQMaxLatency).W))
    val train           = Flipped(Decoupled(new PrefetchTrain(p)))
    val req             = Decoupled(new PrefetchRequest(p))
    val translation     = Option.when(params.virtualTrain)(new PrefetchTranslation(p))
    val resp            = Flipped(Decoupled(new PrefetchResponse(p)))
    val offset          = Output(SInt(params.offsetBits.W))
    val disabled        = Output(Bool())
    val phaseEnd        = Output(Bool())
    val trainingDropped = Output(Bool())
    val busy            = Output(Bool())
  })
  val recent             = Module(new RecentRequestTable(addrBits, params))
  private val trainDb    = ChiselDB.createTable(traceName + "Train", new BOPTrainDbEntry(addrBits), basicDB = true)
  private val issueDb    = ChiselDB.createTable(traceName + "Issue", new BOPIssueDbEntry(p), basicDB = true)
  private val feedbackDb = ChiselDB.createTable(traceName + "Feedback", new BOPFeedbackDbEntry(p), basicDB = true)
  val delay              = Module(new DelayQueue(addrBits, params))
  val score              = Module(new OffsetScoreTable(addrBits, params))
  recent.io.lookup     <> score.io.test
  score.io.result      <> recent.io.result
  recent.io.write      <> delay.io.out
  delay.io.delayCycles := io.delayCycles

  val stageValid            = RegInit(false.B)
  val stage                 = Reg(new PrefetchRequest(p))
  // One skid entry, matching the XSCache physical request boundary.
  val skid                  = Module(new Queue(new PrefetchRequest(p), 1, pipe = false, flow = true))
  val pa                    = io.train.bits.address
  val va                    = io.train.bits.vaddr
  val inputAddress          = if (params.virtualTrain) va else pa
  val address               = Cat(inputAddress(addrBits - 1, 6), 0.U(6.W))
  val bytes                 = (score.io.prefetchOffset.pad(addrBits) << 6).asUInt
  val predicted             = (address + bytes)(addrBits - 1, 0)
  val samePage              = address(addrBits - 1, 12) === predicted(addrBits - 1, 12)
  val addressValid          = if (params.virtualTrain) io.train.bits.vaddrValid && va(11, 6) === pa(11, 6) else true.B
  val eligible              = addressValid && io.train.bits.demand && (!io.train.bits.hit || io.train.bits.prefetched)
  val translate             = if (params.virtualTrain) RegInit(false.B) else false.B
  val stageReady            = !stageValid || skid.io.enq.fire
  val confidenceAllowsIssue = if (params.issueConfidenceGate) {
    val penalty = RegInit(0.U(4.W))
    when(score.io.phaseEnd) {
      val weakPhase = score.io.phaseScore < params.badScore.U
      penalty := Mux(weakPhase, Mux(penalty >= 13.U, 15.U, penalty + 2.U), Mux(penalty === 0.U, 0.U, penalty - 1.U))
    }
    penalty < params.issueConfidenceThreshold.U
  } else true.B
  val issue                 = io.enable && io.degree =/= 0.U && !score.io.prefetchDisable &&
    (params.virtualTrain.B || samePage) && confidenceAllowsIssue
  io.train.ready       := !eligible || (score.io.train.ready && stageReady)
  score.io.train.valid := io.train.valid && eligible && stageReady
  score.io.train.bits  := address
  delay.io.in.valid    := io.train.fire && eligible
  delay.io.in.bits     := address(addrBits - 1, 6)
  when(io.train.fire && eligible) {
    stageValid                         := issue
    stage.address                      := (if (params.virtualTrain) Cat(pa(p.addrBits - 1, 12), predicted(11, 0)) else predicted)
    stage.vaddr                        := (if (params.virtualTrain) predicted else 0.U)
    if (params.virtualTrain) translate := !samePage
    stage.unique                       := io.train.bits.unique
    stage.source                       := io.train.bits.source
    stage.prefetchSource               := source.U
    stage.traceTag                     := io.train.bits.traceTag
  }.elsewhen(skid.io.enq.fire) {
    stageValid := false.B
  }
  skid.io.enq.valid    := stageValid && !translate
  skid.io.enq.bits     := stage
  io.translation.foreach { tlb =>
    val sent = RegInit(false.B)
    tlb.req.valid  := stageValid && translate && !sent
    tlb.req.bits   := stage.vaddr
    tlb.resp.ready := sent || tlb.req.fire
    when(tlb.req.fire)(sent := true.B)
    when(tlb.resp.fire) {
      sent          := false.B
      translate     := false.B
      stageValid    := tlb.resp.bits.cacheable && tlb.resp.bits.paddr(11, 0) === stage.vaddr(11, 0)
      stage.address := tlb.resp.bits.paddr
    }
  }
  io.req               <> skid.io.deq
  // Feedback is terminal observability, as in the reference teacher path; it
  // must not add invented positive-hit bonuses to scoreTable.
  io.resp.ready        := true.B
  assert(!io.resp.valid || io.resp.bits.prefetchSource === source.U, "BOP feedback routed to the wrong generator")
  val trainDbBits = Wire(new BOPTrainDbEntry(addrBits))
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
