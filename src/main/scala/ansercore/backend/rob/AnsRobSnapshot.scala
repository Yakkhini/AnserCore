package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.{AnsSnapshotCreate, AnsSnapshotPoint}
import ansercore.backend.rename.AnsSnapshotPtr
import ansercore.utils.CircularQueuePtrHelper
import ansercore.backend.rename.{AnsRenameParams, AnsRenameRedirect, AnsSnapshotPort}

/** CtrlBlock's snapshot directory. RAT/FreeList data remain in Rename; RAB data in ROB. */
class AnsRobSnapshot(val params: BundleParams, val config: AnsRobParams) extends Module {
  private val size                    = AnsRenameParams.renameSnapshotNum
  require(size == 4)
  val io                              = IO(new Bundle {
    val create       = Input(Valid(new AnsSnapshotCreate(params, config)))
    val capture      = Input(Valid(new AnsSnapshotPoint(params, config)))
    val redirect     = Input(Valid(new AnsRenameRedirect(params)))
    val deqPtr       = Input(new AnsRobPtr(config))
    val recovering   = Input(Bool())
    val control      = Output(new AnsSnapshotPort(params))
    val selection    = Output(Valid(new AnsSnapshotPoint(params, config)))
    val full         = Output(Bool())
    val lastSnapshot = Output(Valid(new AnsSnapshotCreate(params, config)))
  })
  val valid                           = RegInit(VecInit.fill(size)(false.B))
  val captured                        = RegInit(VecInit.fill(size)(false.B))
  val mature                          = RegInit(VecInit.fill(size)(false.B))
  val points                          = Reg(Vec(size, new AnsSnapshotPoint(params, config)))
  val enq                             = RegInit(0.U.asTypeOf(new AnsSnapshotPtr(size)))
  val deq                             = RegInit(0.U.asTypeOf(new AnsSnapshotPtr(size)))
  val selected                        = RegInit(0.U.asTypeOf(io.selection))
  val createD1                        = RegNext(io.create, 0.U.asTypeOf(io.create))
  val createD2                        = RegNext(createD1, 0.U.asTypeOf(io.create))
  def slot(ptr: AnsSnapshotPtr): UInt = ptr.value
  val occupancy                       = CircularQueuePtrHelper.distanceBetween(enq, deq)
  val killed                          = VecInit((0 until size).map { i =>
    val ptr = points(i).robPtr
    io.redirect.valid && valid(i) &&
    ptr.needFlush(AnsRobPtr.fromUInt(io.redirect.bits.robIdx, config), io.redirect.bits.flushItself)
  })
  val release                         = !io.recovering && !io.redirect.valid && occupancy =/= 0.U &&
    valid(slot(deq)) && points(slot(deq)).robPtr.isBefore(io.deqPtr)

  io.control                  := 0.U.asTypeOf(io.control)
  io.control.snptDeq          := release
  io.control.flushVec         := killed
  io.control.useSnpt          := selected.valid
  io.control.snptSelect       := selected.bits.slot
  io.selection                := selected
  io.full                     := occupancy === size.U
  io.lastSnapshot.valid       := occupancy =/= 0.U
  io.lastSnapshot.bits.slot   := points(slot(enq - 1.U)).slot
  io.lastSnapshot.bits.robPtr := points(slot(enq - 1.U)).robPtr

  when(release) {
    valid(slot(deq))    := false.B
    captured(slot(deq)) := false.B
    deq                 := deq + 1.U
  }
  when(io.create.valid && !io.redirect.valid) {
    assert(!io.full, "snapshot directory overflow")
    assert(io.create.bits.slot === slot(enq), "Rename and CtrlBlock snapshot indices disagree")
    val i = slot(enq)
    points(i)        := 0.U.asTypeOf(points(i))
    points(i).slot   := i
    points(i).robPtr := io.create.bits.robPtr
    valid(i)         := true.B
    captured(i)      := false.B
    mature(i)        := false.B
    enq              := enq + 1.U
  }
  when(createD2.valid && valid(createD2.bits.slot))(mature(createD2.bits.slot) := true.B)
  when(io.capture.valid) {
    val i = io.capture.bits.slot
    assert(valid(i), "Dispatch captured a nonexistent snapshot")
    assert(points(i).robPtr === io.capture.bits.robPtr, "snapshot group boundary mismatch")
    points(i).rabPtr := io.capture.bits.rabPtr
    captured(i)      := true.B
  }
  when(io.redirect.valid) {
    val tail     = AnsRobPtr.fromUInt(io.redirect.bits.robIdx, config) +
      Mux(io.redirect.bits.flushItself, 0.U, 1.U)
    val eligible = (0 until size).map { offset =>
      val i   = slot(deq + offset.U)
      val ptr = points(i).robPtr
      valid(i) && captured(i) && mature(i) && !ptr.isBefore(io.deqPtr) && ptr.isBefore(tail)
    }
    selected.valid := eligible.reduce(_ || _)
    selected.bits := PriorityMux(eligible.zip((0 until size).map(i => points(slot(deq + i.U)))).reverse)
    for (i <- 0 until size) {
      when(killed(i)) { valid(i) := false.B; captured(i) := false.B; mature(i) := false.B }
    }
    enq           := deq + PopCount(valid.zip(killed).map { case (v, k) => v && !k })
  }
}
