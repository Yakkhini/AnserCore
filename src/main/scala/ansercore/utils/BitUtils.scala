package ansercore.utils

import chisel3._
import chisel3.util._

/** Stateless bit operations shared across backend blocks. */
object BitUtils {
  def rotateLeftOH(oh: UInt, shift: Int, size: Int): UInt = {
    require(size > 0 && shift >= 0 && shift < size, "rotation must stay within the ring")
    if (shift == 0) oh else Cat(oh(size - 1 - shift, 0), oh(size - 1, size - shift))
  }

  /** Lowest selected index wins; preserve the callers' explicit reverse for last-writer priority. */
  def priorityMux[T <: Data](sels: Seq[Bool], vals: Seq[T]): T = {
    require(sels.nonEmpty && sels.length == vals.length, "priority mux needs matched selects and values")
    sels.zip(vals).reverse.foldLeft(vals.head) { case (acc, (sel, value)) => Mux(sel, value, acc) }
  }
}
