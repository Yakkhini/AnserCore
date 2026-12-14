// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.uftb

import chisel3._
import chisel3.util._

abstract class UFTBBundle extends Bundle with HasUFTBParameters

abstract class UFTBModule extends Module with HasUFTBParameters
