// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.rob

import chisel3._
import chisel3.util._
import utils.CircularQueuePtr

/** Ring pointer used by the ROB storage and control blocks. */
class RobPtr(val config: RobParams = RobParams()) extends CircularQueuePtr[RobPtr](config.robSize) {
  require(entries > 1, "a circular pointer needs at least two entries")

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

/** Compare registered occupancy to constants while the request count is being formed. */
private[rob] object RobSpace {
  def apply(used: UInt, requests: Seq[Bool], limit: Int): Bool = {
    val demand = PopCount(requests)
    val room   = (0 to requests.size).map(n => if (n <= limit) used <= (limit - n).U else false.B)
    val fits   = room.head && (1 to requests.size)
      .map { n =>
        room(n) || !PopCount.atLeast(n, requests)
      }
      .reduce(_ && _)
    assert(fits === ((used +& demand) <= limit.U), "capacity threshold differs from demand")
    fits
  }
}

/** Rename allocates sequence numbers; ROB validates them and tracks accepted groups. */
class RobEnqPtr(val config: RobParams) extends Module {
  val io                       = IO(new Bundle {
    val needAlloc            = Input(Vec(config.renameWidth, Bool()))
    val enq                  = Input(Vec(config.renameWidth, Valid(new RobPtr(config))))
    val deqPtr               = Input(new RobPtr(config))
    val nextHead             = Input(new RobPtr(config))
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
  val occupancy                = RegInit(0.U(config.occupancyWidth.W))
  val enqPtr                   = RegInit(0.U.asTypeOf(new RobPtr(config)))
  val lastEnq                  = RegInit(0.U.asTypeOf(Valid(new RobPtr(config))))
  val newGroups                = io.enq.zipWithIndex.map { case (req, lane) =>
    val seen = io.enq.take(lane).map(p => p.valid && p.bits === req.bits).foldLeft(false.B)(_ || _)
    req.valid && !seen && !(lastEnq.valid && lastEnq.bits === req.bits)
  }
  val count                    = PopCount(newGroups)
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
    // A split group can end in this batch without consuming a new slot.
    // Its successor is still exactly the next tail.
    val last     = io.enq.indices.map(i => io.enq(i).valid && !io.enq.drop(i + 1).map(_.valid).foldLeft(false.B)(_ || _))
    val accepted = io.enq.map(_.valid).reduce(_ || _)
    val tails    = io.enq.map(_.bits.next)
    val nextTail = Mux(accepted, Mux1H(last, tails), enqPtr)
    enqPtr    := nextTail
    occupancy := nextTail.toUInt - io.nextHead.toUInt
    assert(nextTail === (enqPtr + count), "accepted tail differs from the new group count")
    when(accepted) {
      lastEnq.valid := true.B
      lastEnq.bits  := Mux1H(last, io.enq.map(_.bits))
    }
  }
  def room(reserve: Int): Bool = RobSpace(occupancy, io.needAlloc, config.robSize - reserve)
  io.canAccept := !io.blocked && room(config.renameReserve)
  io.canAcceptForDispatch := !io.blocked && room(config.dispatchReserve)
  io.isEmpty := occupancy === 0.U
  io.isFull := occupancy === config.robSize.U
  io.occupancy := occupancy
  io.enqPtr := enqPtr
  assert(occupancy <= config.robSize.U, "ROB occupancy overflow")
  assert(io.deqCount <= occupancy, "ROB occupancy underflow")
}
