// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.tage

import chisel3._
import chisel3.util._

abstract class TAGEBundle extends Bundle with HasTAGEParameters
abstract class TAGEModule extends Module with HasTAGEParameters
