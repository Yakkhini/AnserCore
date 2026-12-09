// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mmu

sealed trait SvMode {
  def Levels: Int
}

object SvMode {
  case object Sv39 extends SvMode { val Levels = 3 }
  case object Sv48 extends SvMode { val Levels = 4 }
  case object Sv57 extends SvMode { val Levels = 5 }
}

object MMUConstant {
  val PageOffsetWidth = 12
  val LevelVpnWidth   = 9
  val PpnWidth        = 44
}
