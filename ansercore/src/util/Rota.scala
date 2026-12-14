/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package utils

import chisel3._

object Rota {
  sealed trait Direction
  case object Left  extends Direction
  case object Right extends Direction

  /** Rotates elements by a fixed amount. For hardware elements this only reorders wires.
    *
    * For inputs (a, b, c), Left by one gives (b, c, a) and Right gives (c, a, b).
    */
  def apply[T](in: Seq[T], amount: Int, direction: Direction): Seq[T] = {
    require(in.nonEmpty, "Rota input must not be empty")
    require(amount >= 0, "Rota amount must be non-negative")

    val size             = in.length
    val shift            = amount % size
    val split            = direction match {
      case Left  => shift
      case Right => size - shift
    }
    val (prefix, suffix) = in.splitAt(split)
    suffix ++ prefix
  }

  def apply[T <: Data](in: Vec[T], amount: Int, direction: Direction): Vec[T] = {
    val elements: Seq[T] = in
    val rotated          = apply(elements, amount, direction)
    VecInit(rotated)
  }
}
