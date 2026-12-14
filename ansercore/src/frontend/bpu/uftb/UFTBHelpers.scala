// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.uftb

import chisel3._
import chisel3.util._
import ansercore.frontend.bpu.ftb.TargetStatus

trait UFTBHelper extends HasUFTBParameters {

  def getTag(pc: UInt): UInt = {
    require(pc.getWidth == PCWidth)
    pc(TagWidth - 1, 0)
  }

  def getTarget(pc: UInt, tarStat: TargetStatus.Type, lower: UInt): UInt = {
    require(pc.getWidth == PCWidth)
    val lowerWidth = lower.getWidth

    val pcHigh = pc(PCWidth - 1, lowerWidth)
    Cat(TargetStatus.targetHigh(tarStat, pcHigh), lower)
  }
}
