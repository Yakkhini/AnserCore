// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend

import ansercore.frontend.ftq.HasFTQParameters

/** Backend projection of the frontend-owned configuration, without a second wire definition. */
object BackendParameters extends HasFTQParameters {
  val decodeWidth: Int           = DecodeWidth
  val ftqEntries: Int            = FTQSize
  val fetchBlockNumSlots: Int    = FetchBlockNumSlots
  val fetchBlockOffsetWidth: Int = FetchBlockOffsetWidth
  val pcWidth: Int               = PCWidth
  val numPredQueryPorts: Int     = NumPredQueryPorts
  require(numPredQueryPorts == 5, "the backend requires five independent combinational FTQ query ports")
}
