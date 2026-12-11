// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mmu

import chisel3._
import ansercore.HasAnserParameters

trait MMUHelpers {
  this: HasAnserParameters =>

  def getVPN(vAddr: UInt): UInt = {
    require(vAddr.getWidth == vaddrWidth)
    vAddr(vaddrWidth - 1, PageOffsetWidth)
  }
}
