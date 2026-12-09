// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mmu

import ansercore.AnserBundle

abstract class MMUBundle extends AnserBundle {
  require(ppnWidth <= MMUConstant.PpnWidth)
}
