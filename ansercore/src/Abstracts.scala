// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore

import chisel3._
import chisel3.util._

abstract class AnserBundle extends Bundle with HasAnserParameters
abstract class AnserModule extends Module with HasAnserParameters
