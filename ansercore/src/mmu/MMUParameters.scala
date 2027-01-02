// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mmu

import scala.util.DynamicVariable

object MMUParameters {
  private[ansercore] val defaultMode = new DynamicVariable[SvMode](SvMode.Sv48)
}

case class MMUParameters(svMode: SvMode = MMUParameters.defaultMode.value)
