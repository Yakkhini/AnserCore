// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache

import ansercore.Parameters
import chisel3._

abstract class DCacheBundle(implicit override val p: Parameters)
    extends Bundle
    with HasDCacheParameters
    with MemoryOpConstants

abstract class DCacheModule(implicit override val p: Parameters) extends Module with DCacheHelpers
