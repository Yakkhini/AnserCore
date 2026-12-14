// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.ftb

import chisel3._
import chisel3.util._

abstract class FTBBundle extends Bundle with HasFTBParameters
abstract class FTBModule extends Module with HasFTBParameters
