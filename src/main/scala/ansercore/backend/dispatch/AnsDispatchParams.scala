/* Static Dispatch configuration (design sections 4.1/5.3): IQ composition, fuType routing, LSQ depth and
 * wakeup/writeback ports. Uses Int3, Fp2 and Mem3 IQs, each with two enqueue ports. MemScheduler duplicates STD0
 * in the same cycle without consuming a Dispatch port. IQNum differs from IQEnqSum. Load balancing selects dequeue
 * ports by exuIdx, then maps back to their owning IQs.
 */
package ansercore.backend.dispatch

import chisel3.util.log2Up

import ansercore.backend.Bundles.FuType
import ansercore.backend.issue.AnsIssueParams

/** Static properties of one issue queue. */
final case class AnsIQParams(
  name:       String,
  fuTypes:    Seq[Int],
  numEntries: Int,
  numEnq:     Int     = 2,
  numDeq:     Int     = 1,
  isFp:       Boolean = false,
  isMem:      Boolean = false,
) {
  require(fuTypes.nonEmpty, s"$name must accept at least one fuType")
  require(numEntries > 0 && numEnq > 0 && numDeq > 0, s"$name has invalid dimensions")
}

/** FuTypes sharing a candidate dequeue-port/EXU set for load balancing. */
final case class AnsIQGroup(fuTypes: Seq[Int], exuIdx: Seq[Int]) {
  require(fuTypes.nonEmpty && exuIdx.nonEmpty, "IQ group must not be empty")
  require(exuIdx.distinct.size == exuIdx.size, "IQ group exu indices must be unique")
}

object AnsDispatchParams {
  // Fixed IQ order: Int IQ0-2, Fp IQ0-1, LDU0, LDU1 and STA0.
  val intIQ0 = 0
  val intIQ1 = 1
  val intIQ2 = 2
  val fpIQ0  = 3
  val fpIQ1  = 4
  val ldu0   = 5
  val ldu1   = 6
  val sta0   = 7

  // Issue parameters are the sole source of IQ topology, capacities and port counts.
  val iqList: Seq[AnsIQParams] = AnsIssueParams.dispatchIQs.map { iq =>
    AnsIQParams(
      name       = iq.name,
      fuTypes    = iq.fuTypes,
      numEntries = iq.numEntries,
      numEnq     = iq.numEnq,
      numDeq     = iq.numDeq,
      isFp       = iq.isFp,
      isMem      = iq.isMem,
    )
  }

  // Global EXU indices come exclusively from AnsIssueParams.
  val exuALU0: Int = AnsIssueParams.exuIdxOf("ALU0")
  val exuMUL0: Int = AnsIssueParams.exuIdxOf("MUL0")
  val exuALU1: Int = AnsIssueParams.exuIdxOf("ALU1")
  val exuMUL1: Int = AnsIssueParams.exuIdxOf("MUL1")
  val exuALU2: Int = AnsIssueParams.exuIdxOf("ALU2")
  val exuBJU0: Int = AnsIssueParams.exuIdxOf("BJU0")
  val exuFEX0: Int = AnsIssueParams.exuIdxOf("FEX0")
  val exuFEX1: Int = AnsIssueParams.exuIdxOf("FEX1")
  val exuFEX2: Int = AnsIssueParams.exuIdxOf("FEX2")
  val exuLDU0: Int = AnsIssueParams.exuIdxOf("LDU0")
  val exuLDU1: Int = AnsIssueParams.exuIdxOf("LDU1")
  val exuSTA0: Int = AnsIssueParams.exuIdxOf("STA0")

  /** Number of IQs, distinct from the total enqueue-port count IQEnqSum. */
  val IQNum: Int          = iqList.size
  val IQEnqSum: Int       = iqList.map(_.numEnq).sum
  val iqEnqBase: Seq[Int] = iqList.scanLeft(0)(_ + _.numEnq).init

  def iqEnqPort(iq: Int, slot: Int = 0): Int = iqEnqBase(iq) + slot

  /** Map exuIdx to Dispatch IQ index in AnsIssueParams.dispatchIQs order. */
  val exuToIQ: Map[Int, Int] = AnsIssueParams.dispatchIQs.zipWithIndex.flatMap { case (iq, i) =>
    iq.exus.map(_.exuIdx -> i)
  }.toMap

  require(
    iqList.map(_.name) == AnsIssueParams.dispatchIQs.map(_.name),
    "AnsDispatchParams.iqList must match AnsIssueParams.dispatchIQs",
  )
  require(
    iqList.map(_.numEnq) == AnsIssueParams.dispatchIQs.map(_.numEnq),
    "AnsDispatchParams.iqList enq widths must match AnsIssueParams.dispatchIQs",
  )

  val iqValidNumWidth: Int = log2Up(iqList.map(_.numEntries).max + 1)

  /** Balance fuTypes with multiple eligible dequeue ports by port occupancy. */
  val multiIQGroups: Seq[AnsIQGroup] = Seq(
    AnsIQGroup(Seq(FuType.alu), Seq(exuALU0, exuALU1, exuALU2)),
    AnsIQGroup(Seq(FuType.mul, FuType.bku), Seq(exuMUL0, exuMUL1)),
    AnsIQGroup(Seq(FuType.falu, FuType.fmac), Seq(exuFEX0, exuFEX2)),
    AnsIQGroup(Seq(FuType.ldu), Seq(exuLDU0, exuLDU1)),
  )

  /** FuTypes with exactly one eligible dequeue port. */
  val singleIQ: Seq[(Int, Int)] = Seq(
    FuType.brh   -> exuBJU0,
    FuType.jmp   -> exuBJU0,
    FuType.div   -> exuMUL0,
    FuType.csr   -> exuMUL0,
    FuType.fence -> exuMUL0,
    FuType.fcvt  -> exuFEX0,
    FuType.fdiv  -> exuFEX1,
    FuType.stu   -> exuSTA0,
    FuType.mou   -> exuSTA0,
  )

  for {
    (group, g) <- multiIQGroups.zipWithIndex
    e          <- group.exuIdx
  } {
    require(
      AnsIssueParams.exuByIndex(e).fuTypes.toSet.intersect(group.fuTypes.toSet).nonEmpty,
      s"IQ group $g candidate EXU $e does not accept ${group.fuTypes}",
    )
  }
  for ((fu, e) <- singleIQ) {
    require(
      AnsIssueParams.exuByIndex(e).fuTypes.contains(fu),
      s"single-IQ mapping for fuType $fu points to an incompatible EXU $e",
    )
  }

  // Shadow LSQ depth; synchronize with the MemBlock specification when finalized.
  val lqEntries: Int = 72
  val sqEntries: Int = 64

  // Writeback and wakeup port counts derive from AnsIssueParams topology.
  val nIntWb: Int         = AnsIssueParams.nIntWb
  val nFpWb: Int          = AnsIssueParams.nFpWb
  val nIntWakeUp: Int     = AnsIssueParams.nIntWakeUp
  val nFpWakeUp: Int      = AnsIssueParams.nFpWakeUp
  val nMemWakeUp: Int     = AnsIssueParams.nMemWakeUp
  val nRegCacheWrite: Int = nIntWakeUp + nMemWakeUp

  // EXU count: six integer, three FP and four memory units (LDU0/LDU1/STA0/STD0).
  val nExu: Int = AnsIssueParams.nExu
}
