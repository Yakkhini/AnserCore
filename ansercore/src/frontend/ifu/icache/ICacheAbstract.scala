// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.icache

import chisel3._
import chisel3.util._

abstract class ICacheBundle extends Bundle with HasICacheParameters
abstract class ICacheModule extends Module with HasICacheParameters
