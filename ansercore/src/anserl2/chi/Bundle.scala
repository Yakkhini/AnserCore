/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.chi

import anserl2._
import chisel3._

class TXBlockBundle    extends Bundle        {
  val blockMSHRReqEntrance = Bool()
  def apply()              = 0.U.asTypeOf(this)
}
class TXDATBlockBundle extends TXBlockBundle {
  val blockSnpReqEntrance = Bool()
  override def apply()    = 0.U.asTypeOf(this)
}
