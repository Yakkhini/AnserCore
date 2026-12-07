/* Rename snapshot ring with renameSnapshotNum slots, following Kunminghu Snapshot semantics. Normal
 * enqueue/dequeue freezes during redirects. flushVec invalidates selected slots and rolls enqPtr back to the first
 * writable slot. Uses AnsSnapshotPtr derived from CircularQueuePtr and an explicit candidate scan for readable RTL
 * correspondence.
 */
package ansercore.backend.rename

import chisel3._
import chisel3.util._
import ansercore.utils.{CircularQueuePtr, CircularQueuePtrHelper}

/** Cursor in snapshot storage, distinct from the ROB/RAB positions stored in a checkpoint. */
class AnsSnapshotPtr(size: Int) extends CircularQueuePtr[AnsSnapshotPtr](size) {
  override protected def newPtr: AnsSnapshotPtr = new AnsSnapshotPtr(entries)
}

class AnsSnapshotGeneratorIO[T <: Data](dataType: T) extends Bundle {
  val enq       = Input(Bool())
  val enqData   = Input(dataType.cloneType)
  val deq       = Input(Bool())
  val redirect  = Input(Bool())
  val flushVec  = Input(Vec(AnsRenameParams.renameSnapshotNum, Bool()))
  val snapshots = Output(Vec(AnsRenameParams.renameSnapshotNum, dataType.cloneType))

  // Queue status for assertions and debug.
  val full     = Output(Bool())
  val empty    = Output(Bool())
  val enqIndex = Output(UInt(AnsRenameParams.snapshotSelectWidth.W))
  val valids   = Output(Vec(AnsRenameParams.renameSnapshotNum, Bool()))
}

class AnsSnapshotGenerator[T <: Data](dataType: T) extends Module {
  val numSnapshots = AnsRenameParams.renameSnapshotNum

  val io = IO(new AnsSnapshotGeneratorIO(dataType))

  val snapshots = Reg(Vec(numSnapshots, dataType.cloneType))
  val enqPtr    = RegInit(0.U.asTypeOf(new AnsSnapshotPtr(numSnapshots)))
  val deqPtr    = RegInit(0.U.asTypeOf(new AnsSnapshotPtr(numSnapshots)))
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
  enqPtr := Mux(io.flushVec.asUInt.orR, nextDeq + PopCount(nextValids), Mux(enqueue, enqPtr + 1.U, enqPtr))
}
