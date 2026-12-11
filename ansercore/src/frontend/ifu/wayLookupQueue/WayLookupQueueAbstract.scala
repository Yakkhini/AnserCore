// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.wayLookupQueue

import chisel3._
import chisel3.util._

abstract class WayLookupQueueBundle extends Bundle with HasWayLookupQueueParameters
abstract class WayLookupQueueModule extends Module with HasWayLookupQueueParameters
