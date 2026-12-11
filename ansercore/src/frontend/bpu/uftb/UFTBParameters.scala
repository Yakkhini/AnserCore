// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.uftb

import chisel3._
import chisel3.util._
import ansercore.frontend.bpu.HasBPUParameters

case class UFTBParameters(
  numWays:  Int = 32,
  TagWidth: Int = 16,
  ctrWidth: Int = 2,
) {}

trait HasUFTBParameters extends HasBPUParameters {
  def uftbParameters = bpuParameters.uftbParameters

  def NumWays  = uftbParameters.numWays
  def TagWidth = uftbParameters.TagWidth
  def CtrWidth = uftbParameters.ctrWidth
}
