// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.ras

import chisel3._
import chisel3.util._
import ansercore.frontend.bpu.HasBPUParameters

case class RASParameters(
  sqDepth: Int = 16,
  rsDepth: Int = 16,
) {}

trait HasRASParameters extends HasBPUParameters {
  implicit def rasParameters: RASParameters = bpuParameters.rasParameters

  def SQDepth = rasParameters.sqDepth
  def RSDepth = rasParameters.rsDepth
}
