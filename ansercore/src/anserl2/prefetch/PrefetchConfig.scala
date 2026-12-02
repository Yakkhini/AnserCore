/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.prefetch

/** Elaboration-time prefetch profile for the current physical-only boundary. */
final case class PrefetchConfig(
  pbop:        Option[BOPParameters] = Some(BOPParameters.pbop),
  degree:      Int                   = 1,
  delayCycles: Int                   = 0,
) {
  require(degree >= 0 && degree < 4, "PBOP degree must fit the two-bit control")
  require(delayCycles >= 0, "PBOP delayCycles must be non-negative")
  pbop.foreach { params =>
    require(!params.virtualTrain, "A3 PBOP profile must be physical; VBOP remains deferred")
    require(delayCycles < params.dQMaxLatency, "PBOP delayCycles must be below the configured delay queue maximum")
  }
}
