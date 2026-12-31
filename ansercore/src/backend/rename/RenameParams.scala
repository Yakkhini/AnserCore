// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Self-contained rename parameters. Define only rename hardware constants here; reuse backend.Bundles for
 * DecodedInst/DynInst pipeline contracts to prevent width drift across frontend and Decode.
 */
package ansercore.backend.rename

import chisel3.util.log2Ceil

import ansercore.backend.Bundles.BundleParams

/** Rename hardware dimensions. Compared with kunminghu-v2, supports scalar integer/FP registers without vector v0/vl/vp
  * FreeLists/RATs, SSIT/WaitTable interfaces or virtualization shadow state.
  */
object RenameParams {

  /** Instructions committed or walked per cycle, matching ROB RABCommitWidth. */
  val RABCommitWidth = 4

  /** Maximum renamed/allocated instructions per cycle, matching the default Bundles.renameWidth. */
  val renameWidth = BundleParams().renameWidth

  /** Total integer/FP physical registers, including initially mapped logical registers. */
  val IntPhyRegs = 180
  val FPPhyRegs  = 160

  /** Integer/FP logical register counts. */
  val IntLogicRegs = 32
  val FPLogicRegs  = 32

  /** FreeList slots: 180 integer physical registers and 160-32 FP slots. */
  val intFreeListSize = IntPhyRegs
  val fpFreeListSize  = FPPhyRegs - FPLogicRegs

  /** RAT/FreeList snapshot slots. */
  val RenameSnapshotNum = 4

  /** RAT source read ports per instruction: two integer (rs1/rs2), three FP (rs1/rs2/rs3). */
  val IntReadPorts = 2
  val FPReadPorts  = 3

  /** Snapshot selection index width. */
  val snapshotSelectWidth = log2Ceil(RenameSnapshotNum)

  /** Compressed instruction-size encoding width. */
  val instrSizeWidth = log2Ceil(renameWidth + 1)
}
