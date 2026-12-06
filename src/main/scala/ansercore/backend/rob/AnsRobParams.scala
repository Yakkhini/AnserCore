package ansercore.backend.rob

import chisel3.util.log2Ceil

import ansercore.backend.Bundles.BundleParams
import ansercore.backend.AnsUopParams
import ansercore.backend.rename.AnsRenameParams

/** ROB-local dimensions. Retirement is row-limited; Rename and RAB remain four-wide. */
final case class AnsRobParams(
  robSize:           Int                      = 128,
  bankCount:         Int                      = 8,
  renameWidth:       Int                      = 4,
  commitWidth:       Int                      = 4,
  walkWidth:         Int                      = 8,
  writebackPorts:    Int                      = 1,
  writebackTopology: Option[AnsRobWbTopology] = None,
  /** Destination-mapping FIFO capacity: a performance/area knob, not a structural bound. Backpressure is handled by
    * `AnsRobRab.canAccept`, so this may stay well below `robSize * renameWidth`. 256 matches the XiangShan-style
    * balance.
    */
  rabSize:           Int                      = 256,
  uop:               AnsUopParams             = AnsUopParams(),
) {
  private def isPowerOfTwo(n: Int): Boolean = n > 0 && (n & (n - 1)) == 0

  require(isPowerOfTwo(robSize), "ROB size must be a power of two")
  require(isPowerOfTwo(bankCount) && bankCount > 1, "ROB needs a power-of-two bank count greater than one")
  require(robSize > bankCount, "each ROB bank needs at least two rows")
  require(renameWidth > 0 && renameWidth <= bankCount, "enqueue width must fit one bank line")
  require(commitWidth > 0 && commitWidth <= bankCount, "commit width must fit one bank line")
  require(walkWidth == bankCount, "Walk scans one complete bank line")
  require(writebackPorts > 0, "ROB needs at least one writeback port")
  val wbTopology: AnsRobWbTopology = writebackTopology.getOrElse(AnsRobWbTopology.generic(writebackPorts))
  require(wbTopology.size == writebackPorts, "completion topology size mismatch")
  val renameReserve: Int           = renameWidth
  val dispatchReserve: Int         = 2 * renameWidth // two in-flight frontend/dispatch batches
  val rabDispatchReserve: Int      = dispatchReserve
  require(robSize > renameReserve + dispatchReserve, "ROB must leave room for dispatch reservations")
  require(isPowerOfTwo(rabSize), "RAB size must be a power of two")
  require(rabSize > rabDispatchReserve, "RAB must keep the dispatch backpressure reserve")

  val rabPtrWidth: Int         = log2Ceil(rabSize) + 1
  val rabCommitCountWidth: Int = log2Ceil(commitWidth * uop.maxArchDestsPerEntry + 1)
  val rabWalkCountWidth: Int   = log2Ceil(walkWidth * uop.maxArchDestsPerEntry + 1)

  val rabCommitWidth: Int    = AnsRenameParams.rabCommitWidth
  val valueWidth: Int        = log2Ceil(robSize)
  val ptrWidth: Int          = valueWidth + 1
  val bankEntries: Int       = robSize / bankCount
  val bankAddrWidth: Int     = log2Ceil(bankCount)
  val rowAddrWidth: Int      = log2Ceil(bankEntries)
  val occupancyWidth: Int    = log2Ceil(robSize + 1)
  val enqueueCountWidth: Int = log2Ceil(renameWidth + 1)
  val commitCountWidth: Int  = log2Ceil(commitWidth + 1)
}

object AnsRobParams {
  def from(params: BundleParams, writebackPorts: Int = 1, writebackTopology: Option[AnsRobWbTopology] = None)
    : AnsRobParams = {
    require(params.renameWidth == AnsRenameParams.rabCommitWidth, "Rename/RAB currently require matching widths")
    val config = AnsRobParams(
      renameWidth       = params.renameWidth,
      uop               = params.uop,
      commitWidth       = params.commitWidth,
      writebackPorts    = writebackPorts,
      writebackTopology = writebackTopology,
    )
    require(params.robIndexWidth == config.ptrWidth, "BundleParams.robIndexWidth must match AnsRobPtr")
    config
  }
}
