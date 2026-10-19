// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend

import chisel3._
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.rename.RenameParams
import ansercore.backend.rob.{RabPtr, RobParams, RobPtr}

/** Creation identifies a storage slot and the ROB boundary before its rename group. */
class SnapshotCreate(val params: BundleParams, val config: RobParams) extends Bundle {
  val slot   = UInt(RenameParams.snapshotSelectWidth.W)
  val robPtr = new RobPtr(config)
}

/** Recovery metadata: the slot selects local RAT/FreeList data; each cursor addresses its own queue. */
class SnapshotPoint(val params: BundleParams, val config: RobParams) extends Bundle {
  val slot   = UInt(RenameParams.snapshotSelectWidth.W)
  val robPtr = new RobPtr(config)
  val rabPtr = new RabPtr(config.rabSize)
}
