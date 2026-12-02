/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import chisel3._
import chisel3.util._

object CHIDataIntegrity {
  def oddParity(data: UInt, bytes: Int): UInt               =
    VecInit((0 until bytes).map(i => data(8 * (i + 1) - 1, 8 * i).xorR ^ true.B)).asUInt
  def checkError(data: UInt, check: UInt, bytes: Int): Bool =
    oddParity(data, bytes) =/= check
}
