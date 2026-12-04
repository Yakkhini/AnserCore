package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.utils.CircularQueuePtr

/** Ring pointer used by the ROB storage and control blocks. */
class AnsRobPtr(val config: AnsRobParams = AnsRobParams()) extends CircularQueuePtr[AnsRobPtr](config.robSize) {
  override protected def newPtr: AnsRobPtr = new AnsRobPtr(config)

  def bank: UInt = value(config.bankAddrWidth - 1, 0)

  def row: UInt = value(config.valueWidth - 1, config.bankAddrWidth)

  /** First entry in the physical bank line, retaining the wrap flag. */
  def lineHeadPtr: AnsRobPtr = AnsRobPtr(flag, (value >> config.bankAddrWidth) << config.bankAddrWidth, config)

  def needFlush(redirect: AnsRobPtr, flushItself: Bool): Bool =
    isAfter(redirect) || (flushItself && this === redirect)
}

object AnsRobPtr {
  def apply(flag: Bool, value: UInt, config: AnsRobParams = AnsRobParams()): AnsRobPtr = {
    val result = Wire(new AnsRobPtr(config))
    result.flag  := flag
    result.value := value
    result
  }

  def fromUInt(value: UInt, config: AnsRobParams): AnsRobPtr =
    CircularQueuePtr.fromUInt(value, new AnsRobPtr(config))
}

/** Rename allocates sequence numbers; ROB validates them and tracks accepted groups. */
class AnsRobEnqPtr(val config: AnsRobParams) extends Module {
  val io        = IO(new Bundle {
    val needAlloc            = Input(Vec(config.renameWidth, Bool()))
    val enq                  = Input(Vec(config.renameWidth, Valid(new AnsRobPtr(config))))
    val deqPtr               = Input(new AnsRobPtr(config))
    val deqCount             = Input(UInt(config.commitCountWidth.W))
    val rewind               = Input(Valid(new AnsRobPtr(config)))
    val blocked              = Input(Bool())
    val canAccept            = Output(Bool())
    val canAcceptForDispatch = Output(Bool())
    val isEmpty              = Output(Bool())
    val isFull               = Output(Bool())
    val occupancy            = Output(UInt(config.occupancyWidth.W))
    val enqPtr               = Output(new AnsRobPtr(config))
  })
  val occupancy = RegInit(0.U(config.occupancyWidth.W))
  val enqPtr    = RegInit(0.U.asTypeOf(new AnsRobPtr(config)))
  val lastEnq   = RegInit(0.U.asTypeOf(Valid(new AnsRobPtr(config))))
  val newGroups = io.enq.zipWithIndex.map { case (req, lane) =>
    val seen = io.enq.take(lane).map(p => p.valid && p.bits === req.bits).foldLeft(false.B)(_ || _)
    req.valid && !seen && !(lastEnq.valid && lastEnq.bits === req.bits)
  }
  val count     = PopCount(newGroups)
  for (lane <- newGroups.indices) {
    when(newGroups(lane)) {
      assert(io.enq(lane).bits === enqPtr + PopCount(newGroups.take(lane)), "non-contiguous ROB allocation")
    }
  }
  when(io.rewind.valid) {
    enqPtr        := io.rewind.bits
    occupancy     := io.rewind.bits.toUInt - io.deqPtr.toUInt
    lastEnq.valid := false.B
  }.otherwise {
    occupancy := occupancy + count - io.deqCount
    enqPtr    := enqPtr + count
    when(io.enq.map(_.valid).reduce(_ || _)) {
      lastEnq.valid := true.B
      lastEnq.bits  := PriorityMux(io.enq.reverse.map(r => r.valid -> r.bits))
    }
  }
  val demand    = occupancy +& PopCount(io.needAlloc)
  io.canAccept            := !io.blocked && demand <= (config.robSize - config.renameReserve).U
  io.canAcceptForDispatch := !io.blocked && demand <= (config.robSize - config.dispatchReserve).U
  io.isEmpty              := occupancy === 0.U
  io.isFull               := occupancy === config.robSize.U
  io.occupancy            := occupancy
  io.enqPtr               := enqPtr
  assert(occupancy <= config.robSize.U, "ROB occupancy overflow")
  assert(io.deqCount <= occupancy, "ROB occupancy underflow")
}
