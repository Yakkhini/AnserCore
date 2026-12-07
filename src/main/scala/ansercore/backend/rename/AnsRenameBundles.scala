/* Self-contained rename interfaces (design section 4.2). RabCommitInfo retains rfWen/fpWen/isMove without vector
 * fields. SnapshotPort uses local parameters rather than global RenameSnapshotNum. AnsFusionInfo carries scalar
 * macro-fusion source-2 selection.
 */
package ansercore.backend.rename

import chisel3._

import ansercore.backend.Bundles.{BundleParams, FusionInfo}
import AnsRenameParams._

/** Early RAT request matching Decode's AnsRatReadRequest; data stays inside Rename. */
class AnsRatReadRequest(val addrWidth: Int) extends Bundle {
  val hold = Bool()
  val addr = UInt(addrWidth.W)
}

/** RAT read port: Decode drives the address and RAT returns data. */
class AnsRatReadPort(val addrWidth: Int, val dataWidth: Int) extends Bundle {
  val hold = Input(Bool())
  val addr = Input(UInt(addrWidth.W))
  val data = Output(UInt(dataWidth.W))
}

/** RAT write port shared by speculative rename/walk and architectural commit updates. */
class AnsRatWritePort(val addrWidth: Int, val dataWidth: Int) extends Bundle {
  val wen  = Bool()
  val addr = UInt(addrWidth.W)
  val data = UInt(dataWidth.W)
}

/** RAT/FreeList metadata for one commit or rollback item. */
class AnsRabCommitInfo(val params: BundleParams = BundleParams()) extends Bundle {
  val ldest  = UInt(params.logicalRegWidth.W)
  val pdest  = UInt(params.physicalRegWidth.W)
  val rfWen  = Bool()
  val fpWen  = Bool()
  val isMove = Bool()
}

/** Commit and rollback information returned by ROB to Rename. */
class AnsRabCommitIO(val params: BundleParams = BundleParams()) extends Bundle {
  val isCommit    = Bool()
  val commitValid = Vec(rabCommitWidth, Bool())
  val isWalk      = Bool()
  val walkValid   = Vec(rabCommitWidth, Bool())
  val info        = Vec(rabCommitWidth, new AnsRabCommitInfo(params))
}

/** RAT/FreeList snapshot enqueue, dequeue, recovery and flush controls. */
class AnsSnapshotPort(val params: BundleParams = BundleParams()) extends Bundle {
  val snptEnq    = Bool()
  val snptDeq    = Bool()
  val useSnpt    = Bool()
  val snptSelect = UInt(snapshotSelectWidth.W)
  val flushVec   = Vec(renameSnapshotNum, Bool())
}

/** Redirect summary containing the target ROB index and whether to flush that instruction itself. */
class AnsRenameRedirect(val params: BundleParams = BundleParams()) extends Bundle {
  val robIdx      = UInt(params.robIndexWidth.W)
  val flushItself = Bool()
}

/** Source-2 selection after scalar macro fusion, corresponding to Decode's AnsFusionDecodeInfo. */
class AnsFusionInfo extends FusionInfo

/** Stall reasons matching the design section 4.2.1 interface. */
class AnsRenameStallReason extends Bundle {
  val integerFreeList  = Bool()
  val floatingFreeList = Bool()
  val walk             = Bool()
  val redirect         = Bool()
  val downstream       = Bool()
}
