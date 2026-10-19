// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Self-contained rename interfaces (design section 4.2). RabCommitInfo retains rfWen/fpWen/isMove without vector
 * fields. SnapshotPort uses local parameters rather than global RenameSnapshotNum. FusionInfo carries scalar
 * macro-fusion source-2 selection.
 */
package ansercore.backend.rename

import chisel3._

import ansercore.backend.Bundles
import ansercore.backend.Bundles.BundleParams
import RenameParams._

/** Early RAT request matching Decode's RatReadRequest; data stays inside Rename. */
class RatReadRequest(val addrWidth: Int) extends Bundle {
  val hold = Bool()
  val addr = UInt(addrWidth.W)
}

/** RAT read port: Decode drives the address and RAT returns data. */
class RatReadPort(val addrWidth: Int, val dataWidth: Int) extends Bundle {
  val hold = Input(Bool())
  val addr = Input(UInt(addrWidth.W))
  val data = Output(UInt(dataWidth.W))
}

/** RAT write port shared by speculative rename/walk and architectural commit updates. */
class RatWritePort(val addrWidth: Int, val dataWidth: Int) extends Bundle {
  val wen  = Bool()
  val addr = UInt(addrWidth.W)
  val data = UInt(dataWidth.W)
}

/** RAT/FreeList metadata for one commit or rollback item. */
class RabCommitInfo(val params: BundleParams = BundleParams()) extends Bundle {
  val ldest  = UInt(params.logicalRegWidth.W)
  val pdest  = UInt(params.physicalRegWidth.W)
  val rfWen  = Bool()
  val fpWen  = Bool()
  val isMove = Bool()
}

/** Commit and rollback information returned by ROB to Rename. */
class RabCommitIO(val params: BundleParams = BundleParams()) extends Bundle {
  val isCommit    = Bool()
  val commitValid = Vec(rabCommitWidth, Bool())
  val isWalk      = Bool()
  val walkValid   = Vec(rabCommitWidth, Bool())
  val info        = Vec(rabCommitWidth, new RabCommitInfo(params))
}

/** RAT/FreeList snapshot enqueue, dequeue, recovery and flush controls. */
class SnapshotPort(val params: BundleParams = BundleParams()) extends Bundle {
  val snptEnq    = Bool()
  val snptDeq    = Bool()
  val useSnpt    = Bool()
  val snptSelect = UInt(snapshotSelectWidth.W)
  val flushVec   = Vec(renameSnapshotNum, Bool())
}

/** Redirect summary containing the target ROB index and whether to flush that instruction itself. */
class RenameRedirect(val params: BundleParams = BundleParams()) extends Bundle {
  val robIdx      = UInt(params.robIndexWidth.W)
  val flushItself = Bool()
}

/** Source-2 selection after scalar macro fusion, corresponding to Decode's FusionDecodeInfo. */
class FusionInfo extends Bundles.FusionInfo

/** Stall reasons matching the design section 4.2.1 interface. */
class RenameStallReason extends Bundle {
  val integerFreeList  = Bool()
  val floatingFreeList = Bool()
  val walk             = Bool()
  val redirect         = Bool()
  val downstream       = Bool()
}
