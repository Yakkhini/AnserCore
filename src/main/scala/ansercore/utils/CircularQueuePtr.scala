package ansercore.utils

import chisel3._
import chisel3.util._

/** A queue position, not an unbounded sequence number.
  *
  * Arithmetic accepts steps in [0, entries]. Age comparisons require positions within a live window shorter than
  * entries; use full/empty helpers for endpoints exactly one capacity apart. Inspired by XiangShan's CircularQueuePtr /
  * HasCircularQueuePtrHelper, with explicit factories and no backend dependencies.
  */
abstract class CircularQueuePtr[T <: CircularQueuePtr[T]](val entries: Int) extends Bundle { self: T =>
  require(entries > 1, "a circular pointer needs at least two entries")
  val valueWidth: Int = log2Ceil(entries)
  val flag            = Bool()
  val value           = UInt(valueWidth.W)

  /** Construct an unbound instance with the same concrete type and dimensions. */
  protected def newPtr: T

  final def toUInt: UInt = Cat(flag, value)
  final def toOH: UInt   = UIntToOH(value, entries)

  final def +(count: UInt): T = {
    val result = Wire(newPtr)
    if (isPow2(entries)) {
      val sum = toUInt +& count
      result.flag  := sum(valueWidth)
      result.value := sum(valueWidth - 1, 0)
    } else {
      val sum     = value +& count
      val wrapped = sum >= entries.U
      result.flag  := flag ^ wrapped
      result.value := Mux(wrapped, sum - entries.U, sum)
    }
    result
  }

  final def -(count: UInt): T = {
    val advanced = this + (entries.U - count)
    val result   = Wire(newPtr)
    result.value := advanced.value
    result.flag  := !advanced.flag
    result
  }

  final def next: T = this + 1.U

  private def checkSize(that: T): Unit =
    require(entries == that.entries, "circular pointer capacities must match")

  final def samePtr(that: T): Bool = {
    checkSize(that)
    flag === that.flag && value === that.value
  }
  final def ===(that: T): Bool     = samePtr(that)
  final def =/=(that: T): Bool     = !samePtr(that)

  final def >(that: T): Bool        = {
    checkSize(that)
    (flag ^ that.flag) ^ (value > that.value)
  }
  final def <(that: T): Bool        = {
    checkSize(that)
    (flag ^ that.flag) ^ (value < that.value)
  }
  final def >=(that:       T): Bool = !(this < that)
  final def <=(that:       T): Bool = !(this > that)
  final def isAfter(that:  T): Bool = this > that
  final def isBefore(that: T): Bool = this < that
}

object CircularQueuePtr {

  /** Explicit flag/value decoding; never depend on Bundle field packing order. */
  def fromUInt[T <: CircularQueuePtr[T]](bits: UInt, gen: T): T = {
    require(bits.getWidth == -1 || bits.getWidth == gen.valueWidth + 1, "circular pointer width mismatch")
    val result = Wire(gen)
    result.flag  := bits(gen.valueWidth)
    result.value := bits(gen.valueWidth - 1, 0)
    result
  }
}

trait HasCircularQueuePtrHelper {
  final def isEmpty[T <: CircularQueuePtr[T]](enq: T, deq: T): Bool = enq.samePtr(deq)

  final def isFull[T <: CircularQueuePtr[T]](enq: T, deq: T): Bool = {
    require(enq.entries == deq.entries, "circular pointer capacities must match")
    enq.flag =/= deq.flag && enq.value === deq.value
  }

  /** Occupied entries from deq to enq, including capacity when full. Requires a valid queue window. */
  final def distanceBetween[T <: CircularQueuePtr[T]](enq: T, deq: T): UInt = {
    require(enq.entries == deq.entries, "circular pointer capacities must match")
    val width    = enq.valueWidth + 1
    val distance = Wire(UInt(width.W))
    distance := Mux(
      enq.flag === deq.flag,
      enq.value.pad(width) - deq.value.pad(width),
      enq.entries.U(width.W) + enq.value - deq.value,
    )
    distance
  }

  final def freeEntries[T <: CircularQueuePtr[T]](enq: T, deq: T): UInt =
    enq.entries.U((enq.valueWidth + 1).W) - distanceBetween(enq, deq)
}

object CircularQueuePtrHelper extends HasCircularQueuePtrHelper
