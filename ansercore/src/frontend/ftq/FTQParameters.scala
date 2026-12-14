// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ftq

import chisel3._
import chisel3.util._
import ansercore.frontend.HasFrontendParameters

case class FTQParameters(
  ftqSize: Int = 32
) {}

trait HasFTQParameters extends HasFrontendParameters {
  implicit def ftqParameters: FTQParameters = frontendParameters.ftqParameters
}
