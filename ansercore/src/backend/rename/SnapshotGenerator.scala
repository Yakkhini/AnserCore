// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Rename snapshot ring with renameSnapshotNum slots, following Kunminghu Snapshot semantics. Normal
 * enqueue/dequeue freezes during redirects. flushVec invalidates selected slots and rolls enqPtr back to the first
 * writable slot. Uses SnapshotPtr derived from CircularQueuePtr and an explicit candidate scan for readable RTL
 * correspondence.
 */
package ansercore.backend.rename

import chisel3._
import chisel3.util._
import utils.{CircularQueuePtr, CircularQueuePtrHelper}

/** Cursor in snapshot storage, distinct from the ROB/RAB positions stored in a checkpoint. */
class SnapshotPtr(size: Int) extends CircularQueuePtr[SnapshotPtr](size) {
  require(entries > 1, "a circular pointer needs at least two entries")
}

class SnapshotGeneratorIO[T <: Data](dataType: T) extends Bundle {
  val enq       = Input(Bool())
  val enqData   = Input(dataType.cloneType)
  val deq       = Input(Bool())
  val redirect  = Input(Bool())
  val flushVec  = Input(Vec(RenameParams.renameSnapshotNum, Bool()))
  val snapshots = Output(Vec(RenameParams.renameSnapshotNum, dataType.cloneType))

  // Queue status for assertions and debug.
  val full     = Output(Bool())
  val empty    = Output(Bool())
  val enqIndex = Output(UInt(RenameParams.snapshotSelectWidth.W))
  val valids   = Output(Vec(RenameParams.renameSnapshotNum, Bool()))
}

class SnapshotGenerator[T <: Data](dataType: T) extends Module {
  val numSnapshots = RenameParams.renameSnapshotNum

  val io = IO(new SnapshotGeneratorIO(dataType))

  val snapshots = Reg(Vec(numSnapshots, dataType.cloneType))
  val enqPtr    = RegInit(0.U.asTypeOf(new SnapshotPtr(numSnapshots)))
  val deqPtr    = RegInit(0.U.asTypeOf(new SnapshotPtr(numSnapshots)))
  val valids    = RegInit(VecInit(Seq.fill(numSnapshots)(false.B)))

  io.snapshots := snapshots
  io.full      := CircularQueuePtrHelper.isFull(enqPtr, deqPtr)
  io.empty     := CircularQueuePtrHelper.isEmpty(enqPtr, deqPtr)
  io.enqIndex  := enqPtr.value
  io.valids    := valids

  // Compute the post-transaction queue before truncating a flushed suffix. This
  // also covers a delayed RAT snapshot arriving together with its invalidation.
  val nextValids = WireInit(valids)
  val dequeue    = !io.redirect && io.deq
  val enqueue    = !io.redirect && !io.full && io.enq
  val nextDeq    = Mux(dequeue, deqPtr + 1.U, deqPtr)
  when(dequeue)(nextValids(deqPtr.value) := false.B)
  when(enqueue) {
    snapshots(enqPtr.value)  := io.enqData
    nextValids(enqPtr.value) := true.B
  }
  for (i <- 0 until numSnapshots) {
    when(io.flushVec(i))(nextValids(i) := false.B)
  }
  valids := nextValids
  deqPtr := nextDeq
  // Prepare both truncation tails before the late admission grant arrives.
  val survivors  = valids.indices.map(i => valids(i) && !(dequeue && deqPtr.value === i.U) && !io.flushVec(i))
  val tail       = nextDeq + PopCount(survivors)
  val addsEntry  = !io.flushVec(enqPtr.value) && !VecInit(survivors)(enqPtr.value)
  val truncated  = Mux(enqueue && addsEntry, tail.next, tail)
  enqPtr := Mux(io.flushVec.asUInt.orR, truncated, Mux(enqueue, enqPtr.next, enqPtr))
  when(io.flushVec.asUInt.orR) {
    assert(truncated === (nextDeq + PopCount(nextValids)), "snapshot truncation lost an accepted entry")
  }
}
