// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mmu

import ansercore.Kconfig

case class MMUParameters(
  svMode: SvMode = Kconfig.svMode match {
    case 39 => SvMode.Sv39
    case 48 => SvMode.Sv48
    case 57 => SvMode.Sv57
  }
)
