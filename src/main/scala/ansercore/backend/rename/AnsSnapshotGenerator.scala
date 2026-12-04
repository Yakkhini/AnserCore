/* 雁栖湖 rename 的通用快照缓冲区。
 *
 * 语义与昆明湖 Snapshot.scala 一致：一个 renameSnapshotNum 槽的环形缓冲，支持
 *   - 正常入队/出队(redirect 周期冻结)；
 *   - flushVec 批量作废指定槽，并把 enqPtr 回退到第一个可写槽。
 *
 * 与昆明湖的差异：用公共 CircularQueuePtr 的 AnsSnapshotPtr 子类，
 * 并把「回退 enqPtr」的候选扫描写成普通 for 循环，便于对照 RTL 阅读。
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

  // 队列状态，供断言与调试使用。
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
