// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu
import chisel3._
import chisel3.util._

import ansercore.frontend.ifu.ibuffer.IBufferParameters
import ansercore.frontend.ifu.icache.ICacheParameters
import ansercore.frontend.ftq.HasFTQParameters
import ansercore.frontend.ifu.wayLookupQueue.WayLookupQueueParameters

case class IFUParameters(
  ibuffer:        IBufferParameters        = IBufferParameters(),
  icache:         ICacheParameters         = ICacheParameters(),
  wayLookupQueue: WayLookupQueueParameters = WayLookupQueueParameters(),
) {}

trait HasIFUParameters extends HasFTQParameters {
  def ifuParameters: IFUParameters = frontendParameters.ifuParameters

  def InstBitsWidth = FrontendBlockBytes * 8
}
