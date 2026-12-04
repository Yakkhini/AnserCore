package ansercore.backend

import chisel3._
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.rename.AnsRenameParams
import ansercore.backend.rob.{AnsRabPtr, AnsRobParams, AnsRobPtr}

/** Creation identifies a storage slot and the ROB boundary before its rename group. */
class AnsSnapshotCreate(val params: BundleParams, val config: AnsRobParams) extends Bundle {
  val slot   = UInt(AnsRenameParams.snapshotSelectWidth.W)
  val robPtr = new AnsRobPtr(config)
}

/** Recovery metadata: the slot selects local RAT/FreeList data; each cursor addresses its own queue. */
class AnsSnapshotPoint(val params: BundleParams, val config: AnsRobParams) extends Bundle {
  val slot   = UInt(AnsRenameParams.snapshotSelectWidth.W)
  val robPtr = new AnsRobPtr(config)
  val rabPtr = new AnsRabPtr(config.rabSize)
}
