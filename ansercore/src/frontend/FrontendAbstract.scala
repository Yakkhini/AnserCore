// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend

import chisel3._
import chisel3.util._

abstract class FrontendBundle extends Bundle with HasFrontendParameters
abstract class FrontendModule extends Module with HasFrontendParameters
