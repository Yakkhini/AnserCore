// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.ibuffer

import chisel3._
import chisel3.util._

abstract class IBufferBundle extends Bundle with HasIBufferParameters
abstract class IBufferModule extends Module with HasIBufferParameters
