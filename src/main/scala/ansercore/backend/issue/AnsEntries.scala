/* Entries：EnqEntry 池 + ComplexEntry 池。
 *
 * 不实现 SimpleEntry：
 *   - EnqEntry 直接接收 Dispatch 指令，可被发射；
 *   - 未被发射的 EnqEntry 以"全转或全不转"的方式迁移到 ComplexEntry；
 *   - ComplexEntry 是最终条目，不可迁移。
 */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._

class AnsEntries(
  val params: BundleParams = BundleParams(),
  val iq:     AnsIssueQueueParams,
) extends Module {
  val io = IO(new AnsEntriesIO(params, iq))

  val numEnq    = iq.numEnq
  val numOthers = iq.numOthers

  val enqEntries    = Seq.fill(numEnq)(Module(new AnsEntry(params, iq, isEnq = true)))
  val othersEntries = Seq.fill(numOthers)(Module(new AnsEntry(params, iq, isEnq = false)))
  val allEntries    = enqEntries ++ othersEntries

  // ---- 广播输入 ----
  def broadcastIn(): Unit = {
    allEntries.zipWithIndex.foreach { case (entry, idx) =>
      entry.io.transSel        := false.B
      entry.io.flush           := io.flush
      entry.io.wakeUpFromWB    := io.wakeUpFromWB
      entry.io.wakeUpFromIQ    := io.wakeUpFromIQ
      entry.io.data0Cancel     := io.data0Cancel
      entry.io.ldCancel        := io.ldCancel
      entry.io.enqWakeUpWB1    := io.enqWakeUpWB1
      entry.io.enqWakeUpIQ1    := io.enqWakeUpIQ1
      entry.io.enqLdCancel1    := io.enqLdCancel1
      entry.io.enqData0Cancel1 := io.enqData0Cancel1
      entry.io.data0Resp       := io.data0Resp
      entry.io.data1Resp       := io.data1Resp
      entry.io.memFeedback.foreach(_ := io.memFeedback.get)
      entry.io.deqSel          := false.B
      entry.io.deqPortIdxWrite := 0.U
      if (idx < numEnq) {
        entry.io.enq := io.enq(idx)
      } else {
        entry.io.enq := 0.U.asTypeOf(Valid(new AnsEntryBundle(params, iq)))
      }
    }
  }
  broadcastIn()

  // ---- 转移：EnqEntry -> ComplexEntry，全转或全不转 ----
  val enqValidForTrans = VecInit(enqEntries.map(_.io.transEntry.valid))
  val othersFree       = VecInit(othersEntries.map(e => !e.io.valid))
  val enqCanTrans      = PopCount(enqValidForTrans) <= PopCount(othersFree)

  def selectSlots(free: UInt, n: Int): Seq[UInt] = {
    if (n == 0) Seq.empty
    else {
      val sel = PriorityEncoderOH(free)
      sel +: selectSlots(free & ~sel, n - 1)
    }
  }
  val slotSels                                   = selectSlots(othersFree.asUInt, numEnq)
  val transSelOH                                 = Wire(Vec(numEnq, UInt(numOthers.W)))
  for (i <- 0 until numEnq) {
    transSelOH(i) := slotSels(i)
  }

  val enqTransSel = VecInit((0 until numEnq).map { i =>
    enqCanTrans && enqValidForTrans(i) && transSelOH(i).orR
  })

  for (i <- 0 until numEnq) {
    enqEntries(i).io.transSel  := enqTransSel(i)
    io.othersEntryEnqSelVec(i) := Fill(numOthers, enqTransSel(i)) & transSelOH(i)
    io.enqEntryEnqReady(i)     := enqEntries(i).io.enqReady
  }

  for (j <- 0 until numOthers) {
    val enqOH = VecInit((0 until numEnq).map(i => enqTransSel(i) && transSelOH(i)(j)))
    val bits  = Mux1H(enqOH, enqEntries.map(_.io.transEntry.bits))
    othersEntries(j).io.enq.valid := enqOH.asUInt.orR
    othersEntries(j).io.enq.bits  := bits
  }

  // ---- 发射选择 ----
  val deqSelVec  = Wire(Vec(numEnq + numOthers, Bool()))
  val deqPortIdx = Wire(Vec(numEnq + numOthers, UInt(math.max(1, log2Ceil(iq.numDeq)).W)))
  for (e <- 0 until numEnq + numOthers) {
    val hitVec = (0 until iq.numDeq).map(d => io.deqSelOH(d).valid && io.deqSelOH(d).bits(e) && io.deqReady(d))
    deqSelVec(e)  := VecInit(hitVec).asUInt.orR
    deqPortIdx(e) := OHToUInt(VecInit(hitVec))
  }
  allEntries.zipWithIndex.foreach { case (entry, e) =>
    entry.io.deqSel          := deqSelVec(e)
    entry.io.deqPortIdxWrite := deqPortIdx(e)
  }

  val issueCandidates = allEntries.map { entry =>
    val candidate = Wire(new AnsSelectedEntry(params, iq))
    candidate.robIdx         := entry.io.entry.bits.status.robIdx
    candidate.fuType         := entry.io.entry.bits.status.fuType
    candidate.payload        := entry.io.entry.bits.payload
    candidate.imm             := entry.io.entry.bits.imm
    candidate.srcType        := VecInit(entry.io.entry.bits.status.srcStatus.map(_.srcType))
    candidate.psrc           := VecInit(entry.io.entry.bits.status.srcStatus.map(_.psrc))
    candidate.regCacheIdx.foreach(_ := VecInit(entry.io.entry.bits.status.srcStatus.map(_.regCacheIdx.get)))
    candidate.dataSources    := entry.io.dataSources
    candidate.exuSources     := entry.io.exuSources
    candidate.loadDependency := entry.io.loadDependency
    candidate.isFirstIssue   := entry.io.isFirstIssue
    candidate.cancel         := entry.io.cancelBypass
    candidate
  }

  for (d <- 0 until iq.numDeq) {
    val othersSel = io.othersEntryOldestSel(d)
    val enqSel    = io.enqEntryOldestSel(d)
    io.deqEntry(d).valid := othersSel.valid || enqSel.valid
    io.deqEntry(d).bits  := Mux(
      othersSel.valid,
      Mux1H(othersSel.bits, issueCandidates.drop(numEnq)),
      Mux1H(enqSel.bits, issueCandidates.take(numEnq)),
    )
  }

  // ---- 汇总状态 ----
  io.valid    := VecInit(allEntries.map(_.io.valid)).asUInt
  io.issued   := VecInit(allEntries.map(_.io.issued)).asUInt
  io.canIssue := VecInit(allEntries.map(_.io.canIssue)).asUInt
  io.fuType   := VecInit(allEntries.map(_.io.fuType))
}
