package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.rename.{AnsRenameParams, AnsRenameRedirect, AnsSnapshotPort}

/** CtrlBlock's snapshot directory. RAT/FreeList data remain in Rename; RAB data in ROB. */
class AnsRobSnapshot(val params: BundleParams, val config: AnsRobParams) extends Module {
  private val size          = AnsRenameParams.renameSnapshotNum
  require(size == 4)
  val io                    = IO(new Bundle {
    val create     = Input(Valid(new AnsRobSnapshotCreate(params)))
    val capture    = Input(Valid(new AnsRobSnapshotPoint(params, config)))
    val redirect   = Input(Valid(new AnsRenameRedirect(params)))
    val deqPtr     = Input(new AnsRobPtr(config))
    val recovering = Input(Bool())
    val control    = Output(new AnsSnapshotPort(params))
    val selection  = Output(Valid(new AnsRobSnapshotPoint(params, config)))
    val full       = Output(Bool())
    val lastEnq    = Output(Valid(UInt(params.robIndexWidth.W)))
  })
  val valid                 = RegInit(VecInit.fill(size)(false.B))
  val captured              = RegInit(VecInit.fill(size)(false.B))
  val mature                = RegInit(VecInit.fill(size)(false.B))
  val points                = Reg(Vec(size, new AnsRobSnapshotPoint(params, config)))
  val enq                   = RegInit(0.U(3.W))
  val deq                   = RegInit(0.U(3.W))
  val selected              = RegInit(0.U.asTypeOf(io.selection))
  val createD1              = RegNext(io.create, 0.U.asTypeOf(io.create))
  val createD2              = RegNext(createD1, 0.U.asTypeOf(io.create))
  def slot(ptr: UInt): UInt = ptr(1, 0)
  val occupancy             = enq - deq
  val killed                = VecInit((0 until size).map { i =>
    val ptr = AnsRobPtr.fromUInt(points(i).robIdx, config)
    io.redirect.valid && valid(i) &&
    ptr.needFlush(AnsRobPtr.fromUInt(io.redirect.bits.robIdx, config), io.redirect.bits.flushItself)
  })
  val release               = !io.recovering && !io.redirect.valid && occupancy =/= 0.U &&
    valid(slot(deq)) && AnsRobPtr.fromUInt(points(slot(deq)).robIdx, config).isBefore(io.deqPtr)

  io.control            := 0.U.asTypeOf(io.control)
  io.control.snptDeq    := release
  io.control.flushVec   := killed
  io.control.useSnpt    := selected.valid
  io.control.snptSelect := selected.bits.slot
  io.selection          := selected
  io.full               := occupancy === size.U
  io.lastEnq.valid      := occupancy =/= 0.U
  io.lastEnq.bits       := points(slot(enq - 1.U)).robIdx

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
    points(i).robIdx := io.create.bits.robIdx
    valid(i)         := true.B
    captured(i)      := false.B
    mature(i)        := false.B
    enq              := enq + 1.U
  }
  when(createD2.valid && valid(createD2.bits.slot))(mature(createD2.bits.slot) := true.B)
  when(io.capture.valid) {
    val i = io.capture.bits.slot
    assert(valid(i), "Dispatch captured a nonexistent snapshot")
    assert(points(i).robIdx === io.capture.bits.robIdx, "snapshot group boundary mismatch")
    points(i).rabPtr := io.capture.bits.rabPtr
    captured(i)      := true.B
  }
  when(io.redirect.valid) {
    val tail     = AnsRobPtr.fromUInt(io.redirect.bits.robIdx, config) +
      Mux(io.redirect.bits.flushItself, 0.U, 1.U)
    val eligible = (0 until size).map { offset =>
      val i   = slot(deq + offset.U)
      val ptr = AnsRobPtr.fromUInt(points(i).robIdx, config)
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
