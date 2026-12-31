// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore

import chisel3._
import chisel3.util._

object CoreConstant {
  val XLEN: Int            = 64
  val MinInstBytes: Int    = 2
  val InstOffsetWidth: Int = log2Ceil(MinInstBytes)
  val CachelineBytes: Int  = Kconfig.cachelineBytes
  val CachelineBits: Int   = CachelineBytes * 8

}
