// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.bpu.ras

import chisel3._
import chisel3.util._
import ansercore.frontend.bpu._

abstract class RASBundle extends BPUBundle with HasRASParameters

abstract class RASModule extends BPUModule with HasRASParameters
