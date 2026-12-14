/*
 * SPDX-FileCopyrightText: 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
 * SPDX-FileCopyrightText: 2020-2021 Peng Cheng Laboratory
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package utils
import chisel3._
import chisel3.util._

class CircularQueuePtr[T <: CircularQueuePtr[T]](val entries: Int) extends Bundle {
  val PTR_WIDTH = log2Up(entries)
  val flag      = Bool()
  val value     = UInt(PTR_WIDTH.W)

  override def toPrintable: Printable =
    p"$flag:$value"

  final def +(v: UInt): T = {
    val entries = this.entries
    val new_ptr = Wire(this.asInstanceOf[T].cloneType)
    if (isPow2(entries)) {
      new_ptr := (Cat(this.flag, this.value) + v).asTypeOf(new_ptr)
    } else {
      val new_value    = this.value +& v
      val diff         = Cat(0.U(1.W), new_value).asSInt - Cat(0.U(1.W), entries.U.asTypeOf(new_value)).asSInt
      val reverse_flag = diff >= 0.S
      new_ptr.flag  := Mux(reverse_flag, !this.flag, this.flag)
      new_ptr.value := Mux(reverse_flag, diff.asUInt, new_value)
    }
    new_ptr
  }

  final def -(v: UInt): T = {
    val flipped_new_ptr = this + (this.entries.U - v)
    val new_ptr         = Wire(this.asInstanceOf[T].cloneType)
    new_ptr.flag  := !flipped_new_ptr.flag
    new_ptr.value := flipped_new_ptr.value
    new_ptr
  }

  final def ===(that: T): Bool =
    this.flag === that.flag &&
      this.value === that.value

  final def ===(that: UInt): Bool = this.value === that

  final def =/=(that: T): Bool =
    this.flag =/= that.flag ||
      this.value =/= that.value

  final def >(that: T): Bool = {
    val differentFlag = this.flag ^ that.flag
    val compare       = this.value > that.value
    differentFlag ^ compare
  }

  final def <(that: T): Bool = {
    val differentFlag = this.flag ^ that.flag
    val compare       = this.value < that.value
    differentFlag ^ compare
  }

  final def >=(that: T): Bool = {
    val differentFlag = this.flag ^ that.flag
    val compare       = this.value >= that.value
    differentFlag ^ compare
  }

  final def <=(that: T): Bool = {
    val differentFlag = this.flag ^ that.flag
    val compare       = this.value <= that.value
    differentFlag ^ compare
  }

  def toOH: UInt = UIntToOH(value, entries)
}

//No Circular flag
class QueuePtr[T <: QueuePtr[T]](val entries: Int) extends Bundle {
  val PTR_WIDTH = log2Up(entries)
  val value     = UInt(PTR_WIDTH.W)

  override def toPrintable: Printable =
    p"$value"

  final def +(v: UInt): T = {
    val entries = this.entries
    val new_ptr = Wire(this.asInstanceOf[T].cloneType)
    if (isPow2(entries)) {
      new_ptr.value := (this.value + v)(PTR_WIDTH - 1, 0)
    } else {
      val new_value    = (this.value +& v)(PTR_WIDTH, 0)
      val diff         = Cat(0.U(1.W), new_value).asSInt - Cat(0.U(1.W), entries.U.asTypeOf(new_value)).asSInt
      val reverse_flag = diff >= 0.S
      new_ptr.value := Mux(reverse_flag, diff.asUInt, new_value)
    }
    new_ptr
  }

  def toOH: UInt = UIntToOH(value, entries)
}

class OneHotQueuePtr(val entries: Int, val withFlag: Boolean = false) extends Bundle {
  require(entries > 0)

  val valueOH = UInt(entries.W)
  val flag    = Option.when(withFlag)(Bool())

  /** Advance by 0 .. entries slots. A full turn preserves valueOH and produces a carry. */
  def advanceWithWrap(step: UInt): (OneHotQueuePtr, Bool) = {
    val stepWidth  = log2Ceil(entries + 1)
    assert(step <= entries.U, "one-hot pointer step exceeds one turn")
    val shift      = step.pad(stepWidth)(stepWidth - 1, 0)
    val shifted    = (valueOH << shift).pad(2 * entries)
    val overflowOH = shifted(2 * entries - 1, entries)
    val wrapped    = overflowOH.orR
    val next       = Wire(new OneHotQueuePtr(entries, withFlag))
    next.valueOH := shifted(entries - 1, 0) | overflowOH
    next.flag.foreach(_ := flag.get ^ wrapped)
    (next, wrapped)
  }

  def +(step: UInt): OneHotQueuePtr = advanceWithWrap(step)._1
}

object OneHotQueuePtr {
  def zero(entries: Int, withFlag: Boolean = false): OneHotQueuePtr = {
    val ptr = Wire(new OneHotQueuePtr(entries, withFlag))
    ptr.valueOH := 1.U
    ptr.flag.foreach(_ := false.B)
    ptr
  }
}

trait HasCircularQueuePtrHelper {

  def isEmpty[T <: CircularQueuePtr[T]](enq_ptr: T, deq_ptr: T): Bool =
    enq_ptr === deq_ptr

  def isFull[T <: CircularQueuePtr[T]](enq_ptr: T, deq_ptr: T): Bool =
    (enq_ptr.flag =/= deq_ptr.flag) && (enq_ptr.value === deq_ptr.value)

  def distanceBetween[T <: CircularQueuePtr[T]](enq_ptr: T, deq_ptr: T): UInt = {
    assert(enq_ptr.entries == deq_ptr.entries)
    Mux(enq_ptr.flag === deq_ptr.flag, enq_ptr.value - deq_ptr.value, enq_ptr.entries.U + enq_ptr.value - deq_ptr.value)
  }

  def hasFreeEntries[T <: CircularQueuePtr[T]](enq_ptr: T, deq_ptr: T): UInt = {
    val free_deq_ptr = enq_ptr
    val free_enq_ptr = WireInit(deq_ptr)
    free_enq_ptr.flag := !deq_ptr.flag
    distanceBetween(free_enq_ptr, free_deq_ptr)
  }

  def circularRangMask[T <: CircularQueuePtr[T]](startPtr: T, endPtr: T): UInt = {
    require(startPtr.entries == endPtr.entries)

    val numEntries     = startPtr.entries
    val startLowerMask = UIntToOH(startPtr.value, numEntries) - 1.U
    val endLowerMask   = UIntToOH(endPtr.value, numEntries) - 1.U

    // [start, end)
    val rangMask = startLowerMask ^ endLowerMask

    Mux(
      startPtr.flag === endPtr.flag,
      rangMask,
      ~rangMask,
    )
  }

  def isAfter[T <: CircularQueuePtr[T]](left: T, right: T): Bool = left > right

  def isBefore[T <: CircularQueuePtr[T]](left: T, right: T): Bool = left < right

  def isNotAfter[T <: CircularQueuePtr[T]](left: T, right: T): Bool = left <= right

  def isNotBefore[T <: CircularQueuePtr[T]](left: T, right: T): Bool = left >= right
}
