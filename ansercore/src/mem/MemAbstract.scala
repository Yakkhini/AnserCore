// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem

import chisel3._
import chisel3.util._

abstract class MemBundle extends Bundle with HasMemParameters
abstract class MemModule extends Module with HasMemParameters
