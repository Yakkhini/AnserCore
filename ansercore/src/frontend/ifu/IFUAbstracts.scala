// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu

import chisel3._
import chisel3.util._

abstract class IFUBundle extends Bundle with HasIFUParameters

abstract class IFUModule extends Module with HasIFUParameters
