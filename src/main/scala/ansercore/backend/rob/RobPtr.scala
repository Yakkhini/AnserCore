package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.utils.CircularQueuePtr

/** Ring pointer used by the ROB storage and control blocks. */
class RobPtr(val config: RobParams = RobParams()) extends CircularQueuePtr[RobPtr](config.robSize) {
  override protected def newPtr: RobPtr = new RobPtr(config)

  def bank: UInt = value(config.bankAddrWidth - 1, 0)

  def row: UInt = value(config.valueWidth - 1, config.bankAddrWidth)

  /** First entry in the physical bank line, retaining the wrap flag. */
  def lineHeadPtr: RobPtr = RobPtr(flag, (value >> config.bankAddrWidth) << config.bankAddrWidth, config)

  def needFlush(redirect: RobPtr, flushItself: Bool): Bool =
    isAfter(redirect) || (flushItself && this === redirect)
}

object RobPtr {
  def apply(flag: Bool, value: UInt, config: RobParams = RobParams()): RobPtr = {
    val result = Wire(new RobPtr(config))
    result.flag  := flag
    result.value := value
    result
  }

  def fromUInt(value: UInt, config: RobParams): RobPtr =
    CircularQueuePtr.fromUInt(value, new RobPtr(config))
}

/** Rename allocates sequence numbers; ROB validates them and tracks accepted groups. */
class RobEnqPtr(val config: RobParams) extends Module {
  val io        = IO(new Bundle {
    val needAlloc            = Input(Vec(config.renameWidth, Bool()))
    val enq                  = Input(Vec(config.renameWidth, Valid(new RobPtr(config))))
    val deqPtr               = Input(new RobPtr(config))
    val deqCount             = Input(UInt(config.commitCountWidth.W))
    val rewind               = Input(Valid(new RobPtr(config)))
    val blocked              = Input(Bool())
    val canAccept            = Output(Bool())
    val canAcceptForDispatch = Output(Bool())
    val isEmpty              = Output(Bool())
    val isFull               = Output(Bool())
    val occupancy            = Output(UInt(config.occupancyWidth.W))
    val enqPtr               = Output(new RobPtr(config))
  })
  val occupancy = RegInit(0.U(config.occupancyWidth.W))
  val enqPtr    = RegInit(0.U.asTypeOf(new RobPtr(config)))
  val lastEnq   = RegInit(0.U.asTypeOf(Valid(new RobPtr(config))))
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
