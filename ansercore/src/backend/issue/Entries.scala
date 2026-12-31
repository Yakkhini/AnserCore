// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* EnqEntry and ComplexEntry pools, without SimpleEntry. EnqEntry accepts Dispatch instructions and can issue
 * directly. Unissued EnqEntries transfer together or not at all into ComplexEntry, the final non-migrating pool.
 */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles.{IssueQueueParams => _, _}

class Entries(
  val params: BundleParams = BundleParams(),
  val iq:     IssueQueueParams,
) extends Module {
  val io = IO(new EntriesIO(params, iq))

  val numEnq    = iq.numEnq
  val numOthers = iq.numOthers

  val enqEntries    = Seq.fill(numEnq)(Module(new Entry(params, iq, isEnq = true, captureHistory = true)))
  val othersEntries = Seq.fill(numOthers)(Module(new Entry(params, iq, isEnq = false)))
  val allEntries    = enqEntries ++ othersEntries

  // Broadcast inputs.
  def broadcastIn(): Unit = {
    allEntries.zipWithIndex.foreach { case (entry, idx) =>
      entry.io.transSel        := false.B
      entry.io.flush           := io.flush
      entry.io.wakeUpFromWB    := io.wakeUpFromWB
      entry.io.wakeUpFromIQ    := io.wakeUpFromIQ
      entry.io.data0Cancel     := io.data0Cancel
      entry.io.ldCancel        := io.ldCancel
      entry.io.history.foreach(_ := io.history)
      entry.io.data0Resp       := io.data0Resp
      entry.io.data1Resp       := io.data1Resp
      entry.io.memFeedback.foreach(_ := io.memFeedback.get)
      entry.io.deqSel          := false.B
      entry.io.deqPortIdxWrite := 0.U
      if (idx < numEnq) {
        entry.io.enq := io.enq(idx)
      } else {
        entry.io.enq := 0.U.asTypeOf(Valid(new EntryBundle(params, iq)))
      }
    }
  }
  broadcastIn()

  // All-or-none transfer from EnqEntry to ComplexEntry.
  val enqValidForTrans                        = VecInit(enqEntries.map(_.io.transEntry.valid))
  val othersFree                              = VecInit(othersEntries.map(e => !e.io.valid))
  // Count free slots in parallel with selecting them. Slot i always uses the
  // (i+1)th hole, even if a lower enqueue port has no instruction to move.
  // Cache the exact free thresholds at the same edge as the entry valid
  // bits. Newly released slots become available on the next cycle only.
  val nextFree                                = othersEntries.map(e => !e.io.nextValid)
  // Two distinct indices disagree on at least one bit. Compute the OR
  // of each half in parallel rather than building a binary population count.
  private def hasPair(slots: Seq[Bool]): Bool =
    (0 until log2Ceil(slots.size))
      .map { bit =>
        val (a, b) = slots.indices.partition(i => ((i >> bit) & 1) == 0)
        a.map(slots).reduce(_ || _) && b.map(slots).reduce(_ || _)
      }
      .foldLeft(false.B)(_ || _)
  val room                                    = (1 to numEnq).map(n => if (n == 1) nextFree.reduce(_ || _) else hasPair(nextFree))
  val freeAtLeast                             = room.zipWithIndex.map { case (fits, i) => RegNext(fits, (i < numOthers).B) }
  def fits(moving: Seq[Bool]): Bool           =
    freeAtLeast.indices.map(i => freeAtLeast(i) || !PopCount.atLeast(i + 1, moving)).reduce(_ && _)
  val enqCanTrans                             = fits(enqValidForTrans)
  // Dispatch is blocked on any flush. Its ready path need not wait for a
  // per-entry age comparison or for the actual destination one-hot.
  val pending                                 = enqEntries.map(e => e.io.nextValid && !e.io.nextIssued)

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
    if (numEnq == 1 || i == 1) enqValidForTrans(i) && freeAtLeast(i)
    else enqValidForTrans(i) && (freeAtLeast(1) || (freeAtLeast.head && !enqValidForTrans(1)))
  })

  for (i <- 0 until numEnq) {
    assert(enqTransSel(i) === (enqCanTrans && enqValidForTrans(i) && freeAtLeast(i)), "transfer changed the slot order")
    enqEntries(i).io.transSel  := enqTransSel(i)
    io.othersEntryEnqSelVec(i) := Fill(numOthers, enqTransSel(i)) & transSelOH(i)
    val transfer =
      if (numEnq == 1) room.head
      else if (i == 0) room(1) || (room.head && !pending(1))
      else room(1)
    val slot     = enqEntries(i).io
    io.enqEntryEnqReady(i) := RegNext(!slot.nextValid || (!slot.nextIssued && transfer), true.B)
    when(!io.flush.valid) {
      assert(io.enqEntryEnqReady(i) === enqEntries(i).io.enqReady, "enqueue readiness must match the physical transfer")
    }
    assert(freeAtLeast(i) === transSelOH(i).orR, "slot threshold differs from actual free slot")
  }

  for (j <- 0 until numOthers) {
    // Hole i always belongs to port i, even when older ports are idle.
    // Select the payload using that assignment alone. Gate writeback
    // overlays with the accepted one-hot so no disabled port contributes.
    val source = VecInit(transSelOH.map(_(j))).asUInt
    val grant  = source & enqTransSel.asUInt
    val accept = grant.orR
    val bits   = Mux1H(source, enqEntries.map(_.io.transEntry.bits))
    othersEntries(j).io.movedWB.get := Mux1H(grant, enqEntries.map(_.io.transferWB.get))
    othersEntries(j).io.enq.valid   := accept
    othersEntries(j).io.enq.bits    := bits
    // A transferred entry was unissued at the start of this cycle.
    // Route the selected port directly to its destination alongside the payload.
    val selected  = VecInit(io.deqSelOH.map(sel => (sel.bits(numEnq - 1, 0) & source).orR))
    val moved     = othersEntries(j).io.enq.bits.status
    val surviving = VecInit(enqEntries.map(e => !e.io.cancelBypass)).asUInt & source
    moved.issued     := io.deqSelOH.map(sel => (sel.bits(numEnq - 1, 0) & surviving).orR).reduce(_ || _)
    moved.issueTimer := Mux(selected.asUInt.orR, IssueTimer.Data0.U, IssueTimer.Saturated.U)
    moved.deqPortIdx := (if (iq.numDeq == 1) 0.U else OHToUInt(selected))
    when(accept) {
      assert(PopCount(source) === 1.U, "migration must have exactly one source")
      assert(moved.asUInt === bits.status.asUInt, "transfer priority changed at the destination")
    }
  }

  // Issue selection.
  val deqSelVec  = Wire(Vec(numEnq + numOthers, Bool()))
  val deqPortIdx = Wire(Vec(numEnq + numOthers, UInt(math.max(1, log2Ceil(iq.numDeq)).W)))
  for (e <- 0 until numEnq + numOthers) {
    val hitVec = io.deqSelOH.map(_.bits(e))
    deqSelVec(e)  := VecInit(hitVec).asUInt.orR
    deqPortIdx(e) := OHToUInt(VecInit(hitVec))
  }
  allEntries.zipWithIndex.foreach { case (entry, e) =>
    entry.io.deqSel          := deqSelVec(e)
    entry.io.deqPortIdxWrite := deqPortIdx(e)
  }

  val issueCandidates = allEntries.map { entry =>
    val candidate = Wire(new SelectedEntry(params, iq))
    candidate.robIdx         := entry.io.entry.bits.status.robIdx
    candidate.fuType         := entry.io.entry.bits.status.fuType
    candidate.payload        := entry.io.entry.bits.payload
    candidate.imm            := entry.io.entry.bits.imm
    candidate.srcType        := VecInit(entry.io.entry.bits.status.srcStatus.map(_.srcType))
    candidate.psrc           := VecInit(entry.io.entry.bits.status.srcStatus.map(_.psrc))
    candidate.regCacheIdx.foreach(_ := VecInit(entry.io.entry.bits.status.srcStatus.map(_.regCacheIdx.get)))
    candidate.dataSources    := entry.io.dataSources
    candidate.exuSources     := entry.io.exuSources
    candidate.forwardMask    := entry.io.forwardMask
    candidate.loadDependency := entry.io.loadDependency
    candidate.isFirstIssue   := entry.io.isFirstIssue
    candidate
  }

  for (d <- 0 until iq.numDeq) {
    // The same one-hot choice updates the entry and selects its payload.
    assert(
      PopCount(io.deqSelOH(d).bits) === io.deqSelOH(d).valid.asUInt,
      "issue must select exactly one entry when valid",
    )
    io.deqEntry(d).valid := io.deqSelOH(d).valid
    io.deqEntry(d).bits  := Mux1H(io.deqSelOH(d).bits, issueCandidates)
  }

  // Aggregate status.
  io.valid     := VecInit(allEntries.map(_.io.valid)).asUInt
  io.issued    := VecInit(allEntries.map(_.io.issued)).asUInt
  io.uopTags   := VecInit(allEntries.map(_.io.entry.bits.payload.robUopIdx))
  io.tags      := VecInit(allEntries.map(_.io.robIdx))
  io.intWrites := VecInit(issueCandidates.map(_.payload.intWen)).asUInt
  io.fpWrites  := VecInit(issueCandidates.map(_.payload.fpWen)).asUInt
  io.cancelled := VecInit(allEntries.map(_.io.cancelBypass)).asUInt
  io.canIssue  := VecInit(allEntries.map(_.io.canIssue)).asUInt
  io.fuType    := VecInit(allEntries.map(_.io.fuType))
}
