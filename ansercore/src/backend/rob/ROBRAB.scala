// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._
import ansercore.backend.rename.RABCommitIO
import utils.{CircularQueuePtr, CircularQueuePtrHelper}

/** Position in the destination-mapping FIFO, not a ROB instruction index. */
class RABPtr(size: Int) extends CircularQueuePtr[RABPtr](size) {
  require(entries > 1, "a circular pointer needs at least two entries")
}

class ROBRABIO(val params: BundleParams, val config: ROBParams, earlyRequests: Boolean) extends Bundle {
  val enq          = Input(Vec(config.renameWidth, Valid(new ansercore.backend.dispatch.ROBAdmission(params))))
  val demand       = Input(UInt(config.enqueueCountWidth.W))
  val needAlloc    = Option.when(earlyRequests)(Input(Vec(config.renameWidth, Bool())))
  val commitSize   = Input(UInt(config.rabCommitCountWidth.W))
  val redirect     = Input(Bool())
  val recovering   = Input(Bool())
  val startWalk    = Input(Valid(new RABPtr(config.rabSize)))
  val walkSize     = Input(UInt(config.rabWalkCountWidth.W))
  val walkLast     = Input(Bool())
  val replayPermit = Input(Bool())
  val finish       = Input(Bool())
  val canAccept    = Output(Bool())
  val commitEnd    = Output(Bool())
  val walkWillEnd  = Output(Bool())
  val walkEnd      = Output(Bool())
  val enqPtr       = Output(new RABPtr(config.rabSize))
  val deqPtr       = Output(new RABPtr(config.rabSize))
  val occupancy    = Output(UInt(config.rabPtrWidth.W))
  val hasPending   = Output(Bool())
  val pending      = Output(UInt(config.rabPtrWidth.W))
  val rabCommits   = Output(new RABCommitIO(params))
}

/** Destination FIFO. ROB retirement grants credits; RAB retirement consumes up to four. */
class ROBRAB(val params: BundleParams, val config: ROBParams, earlyRequests: Boolean = false) extends Module {
  val io                                                         = IO(new ROBRABIO(params, config, earlyRequests))
  private val bankBits                                           = log2Ceil(math.max(config.renameWidth, config.rabCommitWidth))
  private val banks                                              = 1 << bankBits
  private val rows                                               = config.rabSize / banks
  private def bank(ptr:      RABPtr): UInt                       = ptr.value(bankBits - 1, 0)
  private def rowOH(ptr:     RABPtr): UInt                       = UIntToOH(ptr.value >> bankBits, rows)
  private def successor(row: UInt): UInt                         = row.rotateLeft(1 % rows)
  private def rowFor(row:    UInt, first: UInt, b: Int): UInt    = Mux(first > b.U, successor(row), row)
  private def advance(row: UInt, ptr: RABPtr, count: UInt): UInt =
    Mux((bank(ptr) +& count) >= banks.U, successor(row), row)

  val entries      = Reg(Vec(banks, Vec(rows, chiselTypeOf(io.rabCommits.info.head))))
  val enqRow       = RegInit(1.U(rows.W))
  val deqRow       = RegInit(1.U(rows.W))
  // The shared read port always follows the active pointer. Change
  // direction at the transition edge, not on the row decoder path.
  val readRow      = RegInit(1.U(rows.W))
  val readBank     = RegInit(0.U(bankBits.W))
  val enqPtr       = RegInit(0.U.asTypeOf(new RABPtr(config.rabSize)))
  val deqPtr       = RegInit(0.U.asTypeOf(new RABPtr(config.rabSize)))
  val occupancy    = RegInit(0.U(config.rabPtrWidth.W))
  // Separate registered grants from the backlog. Neither retirement nor
  // scan needs to propagate a carry through the budget on the grant cycle.
  val backlog      = RegInit(0.U(config.rabPtrWidth.W))
  val retired      = RegNext(io.commitSize, 0.U)
  val commitBudget = backlog +% retired
  // Credits never wrap. Draining and lane zero only need to know if either
  // source is nonempty; do not put the budget adder on the restore path.
  val hasPending   = backlog.orR || retired.orR
  io.hasPending := hasPending
  assert(hasPending === commitBudget.orR, "RAB credit sum wrapped")
  val walkPtr    = RegInit(0.U.asTypeOf(new RABPtr(config.rabSize)))
  // Old unconsumed credits and the latest scan are both registered.
  // Their sum is available on the same cycle as the old combined budget.
  val carried    = RegInit(0.U(config.rabPtrWidth.W))
  val scanned    = RegInit(0.U(config.rabWalkCountWidth.W))
  val walkBudget = carried +% scanned
  val walking    = RegInit(false.B)
  val lastSeen   = RegInit(false.B)

  val allocate      = io.enq.map(r => r.valid && r.bits.needWriteRF)
  val allocateCount = PopCount(allocate)
  // Rank the destinations independently of the row. Each bank takes at most
  // one mapping, including batches crossing the last row of the ring.
  val requests      = io.enq.map { r =>
    val dest = Wire(chiselTypeOf(io.rabCommits.info.head))
    dest.ldest  := r.bits.logicalDest
    dest.pdest  := r.bits.pdest
    dest.rfWen  := r.bits.intWen
    dest.fpWen  := r.bits.fpWen
    dest.isMove := r.bits.eliminatedMove
    dest
  }
  // Dispatch may stall a suffix, but cannot skip an older requested lane.
  val intent        = io.needAlloc
    .map(mask => io.enq.zip(mask).map { case (e, request) => request && e.bits.needWriteRF })
    .getOrElse(allocate)
  val ranks         = allocate.indices.map(i => PopCount(intent.take(i)))
  for (i <- allocate.indices) {
    when(allocate(i)) {
      assert(intent(i) && ranks(i) === PopCount(allocate.take(i)), "RAB allocation skipped an older mapping")
    }
  }
  val select        = allocate.indices.map(i => UIntToOH(bank(enqPtr) + ranks(i), banks))
  for (b <- 0 until banks) {
    val hit      = allocate.indices.map(i => allocate(i) && select(i)(b))
    val data     = Mux1H(hit, requests)
    val writeRow = rowFor(enqRow, bank(enqPtr), b)
    assert(PopCount(hit) <= 1.U, "RAB bank write collision")
    for (r <- 0 until rows) {
      when(hit.reduce(_ || _) && writeRow(r))(entries(b)(r) := data)
    }
  }
  assert(
    enqRow === rowOH(enqPtr) && deqRow === rowOH(deqPtr) && readRow === Mux(
      walking,
      rowOH(walkPtr),
      rowOH(deqPtr),
    ) && readBank === Mux(walking, bank(walkPtr), bank(deqPtr)),
    "RAB one-hot row disagrees with its generation-tagged pointer",
  )

  val commitCount =
    Mux(walking || io.redirect, 0.U, Mux(commitBudget > config.rabCommitWidth.U, config.rabCommitWidth.U, commitBudget))
  // New scan credits are registered even before the restore acknowledgement. Only credits
  // present at the start of this cycle can reach the shared rename write ports.
  val maySend     = walking && io.replayPermit && !io.redirect
  val walkCount   =
    Mux(!maySend, 0.U, Mux(walkBudget > config.rabCommitWidth.U, config.rabCommitWidth.U, walkBudget))
  val budgetNext  = (walkBudget - walkCount) +& io.walkSize
  val data        = (0 until banks).map(b => Mux1H(rowFor(readRow, readBank, b), entries(b)))
  val start       = UIntToOH(readBank, banks)
  io.walkWillEnd         := maySend && lastSeen && walkBudget <= config.rabCommitWidth.U
  io.rabCommits          := 0.U.asTypeOf(io.rabCommits)
  io.rabCommits.isCommit := !walking && !io.redirect && hasPending
  io.rabCommits.isWalk   := maySend
  for (lane <- 0 until config.rabCommitWidth) {
    io.rabCommits.commitValid(lane) := !walking && !io.redirect && (if (lane == 0) hasPending
                                                                    else commitBudget > lane.U)
    io.rabCommits.walkValid(lane)   := maySend && walkBudget > lane.U
    io.rabCommits.info(lane)        := Mux1H(start.rotateLeft(lane), data)
  }

  val last                                  = allocate.indices.map(i => allocate(i) && !allocate.drop(i + 1).foldLeft(false.B)(_ || _))
  val pushes                                = allocate.indices.map(i => ranks(i) +& 1.U)
  val push                                  = allocate.reduce(_ || _)
  def afterPush[T <: Data](f: UInt => T): T = Mux(push, Mux1H(last, pushes.map(f)), f(0.U))
  enqRow := afterPush(n => advance(enqRow, enqPtr, n))
  val nextDeqRow                            = advance(deqRow, deqPtr, commitCount)
  deqRow := nextDeqRow
  readRow := nextDeqRow
  readBank := bank(deqPtr) +% commitCount
  occupancy := afterPush(n => (occupancy - commitCount) + n)
  enqPtr := afterPush(n => enqPtr + n)
  deqPtr := deqPtr + commitCount
  backlog := commitBudget - commitCount
  when(io.redirect) {
    walking  := false.B
    lastSeen := false.B
    carried  := 0.U
    scanned  := 0.U
  }.elsewhen(io.startWalk.valid) {
    assert(commitBudget === 0.U, "RAB restore before all committed mappings were applied")
    walking  := true.B
    readRow  := rowOH(io.startWalk.bits)
    readBank := bank(io.startWalk.bits)
    walkPtr  := io.startWalk.bits
    carried  := 0.U
    scanned  := 0.U
    lastSeen := false.B
  }.elsewhen(walking) {
    when(!io.finish) {
      readRow  := advance(readRow, walkPtr, walkCount)
      readBank := bank(walkPtr) +% walkCount
    }
    walkPtr := walkPtr + walkCount
    carried := walkBudget - walkCount
    scanned := io.walkSize
    assert(walkCount <= walkBudget, "RAB replay budget underflow")
    assert(
      budgetNext <= CircularQueuePtrHelper.distanceBetween(enqPtr, walkPtr + walkCount),
      "RAB replay exceeds remaining destinations",
    )
    when(lastSeen)(assert(!io.walkSize.orR && !io.walkLast, "ROB scan continued past its final beat"))
    when(io.walkLast)(lastSeen := true.B)
    when(io.finish) {
      assert(io.walkEnd, "RAB truncated before replay finished")
      occupancy := CircularQueuePtrHelper.distanceBetween(walkPtr, deqPtr)
      enqRow    := readRow
      enqPtr    := walkPtr
      walking   := false.B
    }
  }

  assert(occupancy === CircularQueuePtrHelper.distanceBetween(enqPtr, deqPtr), "RAB occupancy lost pointer alignment")
  val limit = config.rabSize - config.rabDispatchReserve
  val fits  = io.needAlloc
    .map { mask =>
      assert(PopCount(mask) === io.demand, "RAB request mask and count disagree")
      ROBSpace(occupancy, mask, limit)
    }
    .getOrElse((occupancy +& io.demand) <= limit.U)
  io.canAccept := !io.recovering && fits
  io.commitEnd := !hasPending && !io.commitSize.orR
  // Confirmation deliberately revokes replayPermit while keeping this condition visible.
  io.walkEnd   := walking && lastSeen && !carried.orR && !scanned.orR
  io.enqPtr    := enqPtr
  io.deqPtr    := deqPtr
  io.occupancy := occupancy
  io.pending   := commitBudget
  assert(occupancy <= config.rabSize.U, "RAB overflow")
  assert(commitBudget <= occupancy, "RAB commit budget exceeds allocated destinations")
  when(io.recovering)(assert(!allocateCount.orR, "RAB allocation during recovery"))
}
