// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ftq

import chisel3._
import chisel3.util._
import ansercore.frontend.FrontendHelper

trait FTQHelper extends FrontendHelper {
  this: HasFTQParameters =>

  // A compressed instruction starts in its ending slot. A 32-bit instruction starts one slot before its high halfword.
  def cfiPC(startPC: UInt, endOffset: UInt, isRVC: Bool): UInt = {
    require(startPC.getWidth == PCWidth)
    val endPC = (startPC + endOffset)(PCWidth - 1, 0)
    Mux(isRVC, endPC, (endPC - 1.U)(PCWidth - 1, 0))
  }
}
