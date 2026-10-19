// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Static issue-domain configuration for Int, Fp and Mem Schedulers; IQ entries/enqueue/dequeue ports; and ExeUnit
 * FuTypes, latencies and PRF/writeback ports. Excludes vector, virtualization, SSIT and store-set prediction.
 * OthersEntry consists only of ComplexEntries. Each IQ has two enqueue ports; MemScheduler duplicates STA0 into
 * STD0 in the same cycle without a Dispatch port.
 */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles
import ansercore.backend.Bundles.{IssueQueueParams => _, _}

/** Static IQ/EXU role; store address and data share fuType but are distinct ports. */
sealed trait MemRole
case object Load         extends MemRole
case object StoreAddress extends MemRole
case object StoreData    extends MemRole

sealed trait SchedulerType
case object IntScheduler extends SchedulerType
case object FpScheduler  extends SchedulerType
case object MemScheduler extends SchedulerType

/** FU latency model: fixed latency uses busy tables and speculative wakeup; uncertain latency wakes only through
  * writeback.
  */
sealed trait FuLatency {
  def value: Option[Int]
}

final case class CertainLatency(cycles: Int) extends FuLatency {
  require(cycles >= 0, "fixed latency must be non-negative")
  def value: Option[Int] = Some(cycles)
}

case object UncertainLatency extends FuLatency {
  def value: Option[Int] = None
}

final case class FuConfig(
  name:        String,
  fuType:      Int,
  latency:     FuLatency,
  writesIntRf: Boolean = true,
  writesFpRf:  Boolean = false,
) {
  require(
    fuType > 0 && fuType < (1 << FuType.width) && Integer.bitCount(fuType) == 1,
    s"$name FU type must be a supported one-hot encoding",
  )
}

/** A physical port and its static arbitration priority. */
final case class ReadPort(port: Int, priority: Int = 0)  {
  require(port >= 0 && priority >= 0)
}
final case class WritePort(port: Int, priority: Int = 0) {
  require(port >= 0 && priority >= 0)
}

/** Static EXU properties. Optional ports carry arbitration priority together with their physical index. Derived integer
  * accessors retain the legacy -1 convention at existing wiring boundaries.
  */
final case class ExuParams(
  name:              String,
  exuIdx:            Int,
  schdType:          SchedulerType,
  fuConfigs:         Seq[FuConfig],
  intReads:          Seq[Option[ReadPort]] = Seq.fill(3)(None),
  fpReads:           Seq[Option[ReadPort]] = Seq.fill(3)(None),
  intWrite:          Option[WritePort]     = None,
  uncertainIntWrite: Option[WritePort]     = None,
  fpWrite:           Option[WritePort]     = None,
  numRegSrc:         Int                   = 3,
  memRole:           Option[MemRole]       = None,
  hasRedirect:       Boolean               = false,
  needPc:            Boolean               = false,
) {
  def intRdPorts: Seq[Int]    = intReads.map(_.fold(-1)(_.port))
  def fpRdPorts: Seq[Int]     = fpReads.map(_.fold(-1)(_.port))
  def intRdPriority: Seq[Int] = intReads.map(_.fold(0)(_.priority))
  def fpRdPriority: Seq[Int]  = fpReads.map(_.fold(0)(_.priority))
  def intWbPort: Int          = intWrite.fold(-1)(_.port)
  def fpWbPort: Int           = fpWrite.fold(-1)(_.port)
  def uncertainIntWbPort: Int = uncertainIntWrite.fold(-1)(_.port)
  def intWbPriority: Int      = intWrite.fold(0)(_.priority)
  def fpWbPriority: Int       = fpWrite.fold(0)(_.priority)
  def sourceCount: Int        = (intReads.zip(fpReads).lastIndexWhere { case (i, f) => i.nonEmpty || f.nonEmpty } + 1).max(1)
  def hasAlu: Boolean         = fuTypes.contains(FuType.alu)
  for (ports <- Seq(intRdPorts, fpRdPorts)) {
    require(ports.filter(_ >= 0).distinct.size == ports.count(_ >= 0), s"$name sources share a physical read port")
  }

  require(fuConfigs.nonEmpty, s"$name must contain at least one FU")
  require(exuIdx >= 0, s"$name EXU index must be non-negative")
  require(numRegSrc > 0, s"$name must have at least one source slot")
  require(fuConfigs.map(_.fuType).distinct.size == fuConfigs.size, s"$name FU types must be unique")
  require(intRdPorts.length == numRegSrc && fpRdPorts.length == numRegSrc, s"$name read-port count mismatch")

  if (splitUncertain) {
    val grouped = uncertainGroups.flatten
    require(uncertainGroups.size == 2 && uncertainGroups.forall(_.nonEmpty), s"$name requires DIV and CSR/FENCE groups")
    require(grouped.distinct.size == grouped.size, s"$name uncertain groups must be disjoint")
    require(
      grouped.toSet == fuConfigs.filter(_.latency.value.isEmpty).map(_.fuType).toSet,
      s"$name uncertain groups must exactly cover uncertain FUs and exclude fixed FUs",
    )
    require(
      fuConfigs.filter(c => grouped.contains(c.fuType)).forall(!_.writesFpRf),
      s"$name uncertain completion cannot write the FP register file",
    )
  }

  def validate(params: BundleParams): Unit = {
    require(memRole.isEmpty || schdType == MemScheduler, s"$name memory role requires MemScheduler")
    require(memRole.isEmpty || !hasCertainFu, s"$name memory wakeup is driven by LSU, not fixed latency")
    require(exuIdx < params.maxExuCount, s"$name EXU index exceeds source encoding capacity")
    require(numRegSrc == params.numSrc, s"$name source count differs from BundleParams")
    require(fuLatencyMap.values.forall(_ <= params.maxLatency), s"$name latency exceeds busy-table capacity")
    require(
      !(hasUncertainFu && fuLatencyMap.values.exists(_ == 0)),
      s"$name cannot mix an uncertain FU with a fixed lat0 FU",
    )
    require(uncertainIntWbPort < IssueParams.nIntWb, s"$name uncertain completion port out of range")
    require(!splitUncertain || uncertainIntWbPort != intWbPort, s"$name completion paths must use separate write ports")
    require(intWbPort < IssueParams.nIntWb && fpWbPort < IssueParams.nFpWb, s"$name writeback port out of range")
    require(
      intRdPorts.forall(_ < IssueParams.nIntRd) && fpRdPorts.forall(_ < IssueParams.nFpRd),
      s"$name read port out of range",
    )
  }

  def isLoad: Boolean           = memRole.contains(Load)
  def isStore: Boolean          = memRole.exists(r => r == StoreAddress || r == StoreData)
  def needsMemFeedback: Boolean = memRole.exists(_ != StoreData)

  /** Shared issue owner with independent DIV and CSR/FENCE completion paths. */
  def splitUncertain: Boolean        = uncertainIntWbPort >= 0
  def uncertainGroups: Seq[Seq[Int]] =
    if (splitUncertain) Seq(Seq(FuType.div), Seq(FuType.csr, FuType.fence)) else Seq.empty
  def uncertainFuMask: BigInt        =
    fuConfigs.filter(_.latency.value.isEmpty).map(c => BigInt(c.fuType)).foldLeft(BigInt(0))(_ | _)

  def fuTypes: Seq[Int] = fuConfigs.map(_.fuType).distinct

  /** Fixed-latency FUs; uncertain FUs do not use speculative wakeup or fixed-latency busy tables. */
  def fuLatencyMap: Map[Int, Int] =
    fixedLatencyMap(fuConfigs)

  private def fixedLatencyMap(configs: Seq[FuConfig]): Map[Int, Int] =
    configs.flatMap(cfg => cfg.latency.value.map(cycles => cfg.fuType -> cycles)).toMap

  def wakeupFuLatencySet: Set[Int] = fuLatencyMap.values.toSet

  def hasCertainFu: Boolean = fuLatencyMap.nonEmpty

  def hasUncertainFu: Boolean = fuConfigs.exists(_.latency.value.isEmpty)

  /** Whether this EXU can source speculative IQ wakeups. */
  def isIQWakeUpSource: Boolean = hasIssueWakeup || isLoad

  def hasIssueWakeup: Boolean = hasCertainFu && (intWbPort >= 0 || fpWbPort >= 0)

  def writesInt: Boolean = intWbPort >= 0
  def writesFp: Boolean  = fpWbPort >= 0

  def readIntRf: Boolean = intRdPorts.exists(_ >= 0)
  def readFpRf: Boolean  = fpRdPorts.exists(_ >= 0)

  def issueTransportShape: IssueTransportShape = IssueTransportShape(
    raw    = fuTypes.exists(f => f == FuType.csr || f == FuType.fence),
    alu    = fuTypes.contains(FuType.alu),
    branch = fuTypes.exists(f => f == FuType.brh || f == FuType.jmp),
    fp     = schdType == FpScheduler,
    atomic = fuTypes.contains(FuType.mou) && !memRole.contains(StoreData),
    mem    = schdType == MemScheduler,
  )

  /** Possible EXU writeback domains/ports for DataPath and WbFuBusyTable. falu compare/classify writes integer results
    * while arithmetic writes FP; fcvt can write either domain; fmac writes only FP. Actual intWen/fpWen determines each
    * instruction's reservation.
    */
  def intWbLatencyMap: Map[Int, Int] =
    if (writesInt) fixedLatencyMap(fuConfigs.filter(_.writesIntRf)) else Map.empty

  def fpWbLatencyMap: Map[Int, Int] =
    if (writesFp) fixedLatencyMap(fuConfigs.filter(_.writesFpRf)) else Map.empty

  def isIntLatencyCertain: Boolean =
    !writesInt || splitUncertain || fuConfigs.filter(_.writesIntRf).forall(_.latency.value.nonEmpty)

  def isFpLatencyCertain: Boolean =
    !writesFp || fuConfigs.filter(_.writesFpRf).forall(_.latency.value.nonEmpty)

  def isIntExeUnit: Boolean = schdType == IntScheduler
  def isFpExeUnit: Boolean  = schdType == FpScheduler
  def isMemExeUnit: Boolean = schdType == MemScheduler

  /** Whether fuType denotes an uncertain-latency operation. */
  def isUncertainFu(fuType: UInt): Bool = {
    val bits = fuConfigs.filter(_.latency.value.isEmpty).map(cfg => fuType === cfg.fuType.U)
    bits.reduceOption(_ || _).getOrElse(false.B)
  }

  /** Whether fuType belongs to a fixed-latency FU. */
  def isFixedFu(fuType: UInt): Bool = {
    val bits = fuConfigs.filter(_.latency.value.nonEmpty).map(cfg => fuType === cfg.fuType.U)
    bits.reduceOption(_ || _).getOrElse(false.B)
  }
}

/** Static IQ properties; each dequeue port corresponds to an ExeUnit. */
final case class IssueQueueParams(
  name:               String,
  iqIdx:              Int,
  schdType:           SchedulerType,
  exus:               Seq[ExuParams],
  numEntries:         Int,
  numEnq:             Int,
  wakeupSourceExuIdx: Seq[Int],
) {
  require(exus.nonEmpty, s"$name must have at least one dequeue port")
  require(numEntries > numEnq, s"$name needs at least one OthersEntry")
  require(numEnq >= 1 && numEnq <= 2, s"$name enq width is 1 or 2")
  require(exus.size <= 2, s"$name supports at most two dequeue ports")
  require(iqIdx >= 0, s"$name IQ index must be non-negative")
  require(exus.map(_.exuIdx).distinct.size == exus.size, s"$name EXU indices must be unique")
  require(exus.forall(_.schdType == schdType), s"$name EXUs must belong to the same scheduler type")
  require(
    wakeupSourceExuIdx.distinct.size == wakeupSourceExuIdx.size && wakeupSourceExuIdx.forall(_ >= 0),
    s"$name wakeup source indices must be unique and non-negative",
  )
  // FU sets on different IQ exits must be disjoint to prevent two exits selecting one entry.
  require(
    exus.combinations(2).forall { case Seq(a, b) => a.fuTypes.toSet.intersect(b.fuTypes.toSet).isEmpty },
    s"$name dequeue ports must accept disjoint FU sets",
  )
  // Two exits of one IQ must not share PRF read/write ports; sharing across IQs is allowed.
  require(
    exus.combinations(2).forall { case Seq(a, b) =>
      val aIntRd = a.intRdPorts.filter(_ >= 0).toSet
      val bIntRd = b.intRdPorts.filter(_ >= 0).toSet
      val aFpRd  = a.fpRdPorts.filter(_ >= 0).toSet
      val bFpRd  = b.fpRdPorts.filter(_ >= 0).toSet
      (aIntRd & bIntRd).isEmpty &&
      (aFpRd & bFpRd).isEmpty &&
      (a.intWbPort < 0 || a.intWbPort != b.intWbPort) &&
      (a.fpWbPort < 0 || a.fpWbPort != b.fpWbPort)
    },
    s"$name dequeue ports must use disjoint PRF ports",
  )

  def isFp: Boolean                                        = schdType == FpScheduler
  def isMem: Boolean                                       = schdType == MemScheduler
  def numSrc: Int                                          = exus.map(_.sourceCount).max
  def readsInt: Boolean                                    = exus.exists(_.readIntRf)
  def readsFp: Boolean                                     = exus.exists(_.readFpRf)
  def sourceReadsInt(slot: Int): Boolean                   = exus.exists(_.intRdPorts(slot) >= 0)
  def sourceReadsFp(slot:  Int): Boolean                   = exus.exists(_.fpRdPorts(slot) >= 0)
  def sourceCanWakeFrom(slot: Int, producer: Int): Boolean = {
    val exu      = IssueParams.exuByIndex(producer)
    // FEX integer results and FP loads wait for actual WB; integer loads use LSU wakeup.
    val integer  = sourceReadsInt(slot) && ((exu.writesInt && !exu.isFpExeUnit) || exu.isLoad)
    val floating = sourceReadsFp(slot) && exu.writesFp
    integer || floating
  }
  def wbWakeUpIndices: Seq[Int]                            =
    (if (readsInt) 0 until IssueParams.nIntWb else Seq.empty) ++
      (if (readsFp) (0 until IssueParams.nFpWb).map(_ + IssueParams.nIntWb) else Seq.empty)

  /** Local indices into the queue's WB vector. A shared port can carry results from any of its producers. */
  def wbSourcesFor(slot: Int): Seq[Int] = {
    val ports = wbWakeUpIndices
    ports.indices.filter { local =>
      if (ports(local) < IssueParams.nIntWb) sourceReadsInt(slot) else sourceReadsFp(slot)
    }
  }

  def needsMemFeedback: Boolean = exus.exists(_.needsMemFeedback)

  def numDeq: Int = exus.size

  def validate(params: BundleParams): Unit = {
    exus.foreach(_.validate(params))
    require(numEntries <= IssueParams.maxEntries, s"$name entry count exceeds issue-bundle capacity")
    require(
      wakeupSourceExuIdx.forall(idx =>
        idx < params.maxExuCount && IssueParams.allExus.exists(e => e.exuIdx == idx && e.isIQWakeUpSource)
      ),
      s"$name references an unavailable IQ wakeup source",
    )
  }

  def fuTypes: Seq[Int] = exus.flatMap(_.fuTypes).distinct

  def numOthers: Int = numEntries - numEnq

  def intRdPorts: Seq[Int] = exus.flatMap(_.intRdPorts).filter(_ >= 0).distinct.sorted

  def fpRdPorts: Seq[Int] = exus.flatMap(_.fpRdPorts).filter(_ >= 0).distinct.sorted

  /** Queue dimensions retained for wakeup topology; selected-entry addresses stay inside the IQ. */
  def issueBundleParams: Bundles.IssueQueueParams =
    Bundles.IssueQueueParams(numEntries = IssueParams.maxEntries, wakeupSourceExuIdx = wakeupSourceExuIdx)

  /** Only register domains read by this IQ are broadcast locally. */
  def wbWakeUpCount: Int = wbWakeUpIndices.size

  /** Whether a dequeue port accepts a fuType. */
  def portAccepts(deqIdx: Int, fuType: UInt): Bool = {
    val bits = exus(deqIdx).fuTypes.map(t => fuType === t.U)
    bits.reduce(_ || _)
  }
}

/** A Scheduler consists of a group of IQs. */
final case class SchedulerParams(
  schdType: SchedulerType,
  iqs:      Seq[IssueQueueParams],
) {
  require(iqs.nonEmpty, "scheduler must contain at least one IQ")
  require(iqs.map(_.iqIdx).distinct.size == iqs.size, "IQ indices must be unique")
  require(iqs.map(_.name).distinct.size == iqs.size, "IQ names must be unique")
  require(iqs.forall(_.schdType == schdType), "IQ scheduler types must match their scheduler")
  require(
    iqs.flatMap(_.exus.map(_.exuIdx)).distinct.size == iqs.map(_.numDeq).sum,
    "an EXU must belong to exactly one IQ within its scheduler",
  )

  def validate(params: BundleParams): Unit = iqs.foreach(_.validate(params))

  /** IQs fed directly by Dispatch; MemScheduler copies STA0 into STD0 without a Dispatch port. */
  val dispatchIQs: Seq[IssueQueueParams] = iqs.filterNot(_.name == "STD0")

  /** Dispatch-visible enqueue-port count, excluding replication destinations. */
  def dispatchEnqPorts: Int = dispatchIQs.map(_.numEnq).sum

  /** fromDispatch port number for an (IQ, enqueue slot) pair. */
  def dispatchPortOf(iq: String, slot: Int): Int = {
    val pos = dispatchIQs.indexWhere(_.name == iq)
    require(pos >= 0, s"$iq is not dispatch-fed in $schdType")
    require(slot >= 0 && slot < dispatchIQs(pos).numEnq, s"$iq enqueue slot $slot out of range")
    dispatchIQs.take(pos).map(_.numEnq).sum + slot
  }

  def numEnqPorts: Int = iqs.map(_.numEnq).sum

  def numDeqPorts: Int = iqs.map(_.numDeq).sum

  /** Global ExeUnit indices corresponding to dequeue ports, in IO.deq order. */
  def deqExuIdx: Seq[Int] = iqs.flatMap(_.exus.map(_.exuIdx))

  def exus: Seq[ExuParams] = iqs.flatMap(_.exus)

  /** IQ wakeup sources received by this Scheduler, ordered by global exuIdx. */
  def wakeupInExuIdx: Seq[Int] = iqs.flatMap(_.wakeupSourceExuIdx).distinct.sorted

  /** IQ wakeup sources produced by this Scheduler. */
  def wakeupOutExuIdx: Seq[Int] = exus.filter(_.isIQWakeUpSource).map(_.exuIdx).sorted

  def iqIdxInScheduler(iqIdx: Int): Int = iqs.indexWhere(_.iqIdx == iqIdx)
}

/** Single source of backend issue-domain topology. */
object IssueParams {
  private def fixed(
    fuType:    Int,
    cycles:    Int,
    name:      String,
    writesInt: Boolean = true,
    writesFp:  Boolean = false,
  ): FuConfig =
    FuConfig(name, fuType, CertainLatency(cycles), writesIntRf = writesInt, writesFpRf = writesFp)

  private def uncertain(
    fuType:    Int,
    name:      String,
    writesInt: Boolean = true,
    writesFp:  Boolean = false,
  ): FuConfig =
    FuConfig(name, fuType, UncertainLatency, writesIntRf = writesInt, writesFpRf = writesFp)

  private def exu(
    name:                           String,
    exuIdx:                         Int,
    schdType:                       SchedulerType,
    fuConfigs:                      Seq[FuConfig],
    intReads:                       Seq[Option[ReadPort]] = Seq.fill(3)(None),
    fpReads:                        Seq[Option[ReadPort]] = Seq.fill(3)(None),
    intWrite:                       Option[WritePort]     = None,
    uncertainIntWrite:              Option[WritePort]     = None,
    fpWrite:                        Option[WritePort]     = None,
    memRole:                        Option[MemRole]       = None,
    hasRedirect:                    Boolean               = false,
    needPc:                         Boolean               = false,
  ): ExuParams =
    ExuParams(
      name              = name,
      exuIdx            = exuIdx,
      schdType          = schdType,
      fuConfigs         = fuConfigs,
      intReads          = intReads,
      fpReads           = fpReads,
      intWrite          = intWrite,
      uncertainIntWrite = uncertainIntWrite,
      fpWrite           = fpWrite,
      memRole           = memRole,
      hasRedirect       = hasRedirect,
      needPc            = needPc,
    )

  // Global ExeUnit order follows the issue-port order below.  Keep it stable:
  // Scheduler wakeup vectors and DataPath bypass data are indexed by exuIdx.
  val intExus: Seq[ExuParams] = Seq(
    exu(
      "ALU0",
      0,
      IntScheduler,
      Seq(fixed(FuType.alu, 0, "alu")),
      intReads          = Seq(Some(ReadPort(0, 0)), Some(ReadPort(1, 0)), None),
      intWrite          = Some(WritePort(0, 0)),
    ),
    exu(
      "MUL0",
      1,
      IntScheduler,
      Seq(
        fixed(FuType.mul, 2, "mul"),
        fixed(FuType.bku, 2, "bku"),
        uncertain(FuType.div, "div"),
        uncertain(FuType.csr, "csr"),
        uncertain(FuType.fence, "fence", writesInt = false),
      ),
      intReads          = Seq(Some(ReadPort(4, 1)), Some(ReadPort(5, 1)), None),
      intWrite          = Some(WritePort(1, 1)),
      uncertainIntWrite = Some(WritePort(3)),
    ),
    exu(
      "ALU1",
      2,
      IntScheduler,
      Seq(fixed(FuType.alu, 0, "alu")),
      intReads          = Seq(Some(ReadPort(2, 0)), Some(ReadPort(3, 0)), None),
      intWrite          = Some(WritePort(1, 0)),
    ),
    exu(
      "MUL1",
      3,
      IntScheduler,
      Seq(
        fixed(FuType.mul, 2, "mul"),
        fixed(FuType.bku, 2, "bku"),
      ),
      intReads          = Seq(Some(ReadPort(0, 1)), Some(ReadPort(1, 1)), None),
      intWrite          = Some(WritePort(2, 1)),
    ),
    exu(
      "ALU2",
      4,
      IntScheduler,
      Seq(fixed(FuType.alu, 0, "alu")),
      intReads          = Seq(Some(ReadPort(4, 0)), Some(ReadPort(5, 0)), None),
      intWrite          = Some(WritePort(2, 0)),
    ),
    exu(
      "BJU0",
      5,
      IntScheduler,
      Seq(fixed(FuType.brh, 0, "brh"), fixed(FuType.jmp, 0, "jmp")),
      intReads          = Seq(Some(ReadPort(2, 1)), Some(ReadPort(3, 1)), None),
      intWrite          = Some(WritePort(0, 1)),
      hasRedirect       = true,
      needPc            = true,
    ),
  )

  val fpExus: Seq[ExuParams] = Seq(
    exu(
      "FEX0",
      6,
      FpScheduler,
      Seq(
        fixed(FuType.falu, 1, "falu", writesInt = true, writesFp  = true),
        fixed(FuType.fmac, 3, "fmac", writesInt = false, writesFp = true),
        fixed(FuType.fcvt, 2, "fcvt", writesInt = true, writesFp  = true),
      ),
      intReads = Seq(Some(ReadPort(0, 2)), None, None),
      fpReads  = Seq(Some(ReadPort(0, 0)), Some(ReadPort(1, 0)), Some(ReadPort(2, 0))),
      intWrite = Some(WritePort(1, 2)),
      fpWrite  = Some(WritePort(0, 0)),
    ),
    exu(
      "FEX1",
      7,
      FpScheduler,
      Seq(uncertain(FuType.fdiv, "fdiv", writesInt = false, writesFp = true)),
      fpReads  = Seq(Some(ReadPort(3, 0)), Some(ReadPort(4, 0)), None),
      fpWrite  = Some(WritePort(1, 0)),
    ),
    exu(
      "FEX2",
      8,
      FpScheduler,
      Seq(
        fixed(FuType.falu, 1, "falu", writesInt = true, writesFp  = true),
        fixed(FuType.fmac, 3, "fmac", writesInt = false, writesFp = true),
      ),
      fpReads  = Seq(Some(ReadPort(0, 1)), Some(ReadPort(1, 1)), Some(ReadPort(2, 1))),
      intWrite = Some(WritePort(2, 3)),
      fpWrite  = Some(WritePort(2, 0)),
    ),
  )

  // Load/store requests leave Backend through mem.request. LSU result ports are separate
  // from execution feedback and from the fixed-latency EXU write-port reservations.
  val memExus: Seq[ExuParams] = Seq(
    exu(
      "LDU0",
      9,
      MemScheduler,
      Seq(uncertain(FuType.ldu, "ldu", writesInt = true, writesFp = true)),
      intReads = Seq(Some(ReadPort(6, 0)), None, None),
      memRole  = Some(Load),
    ),
    exu(
      "LDU1",
      10,
      MemScheduler,
      Seq(uncertain(FuType.ldu, "ldu", writesInt = true, writesFp = true)),
      intReads = Seq(Some(ReadPort(7, 0)), None, None),
      memRole  = Some(Load),
    ),
    exu(
      "STA0",
      11,
      MemScheduler,
      Seq(
        uncertain(FuType.stu, "stu", writesInt = false, writesFp = false),
        uncertain(FuType.mou, "mou", writesInt = false, writesFp = false),
      ),
      intReads = Seq(Some(ReadPort(3, 2)), None, None),
      memRole  = Some(StoreAddress),
    ),
    exu(
      "STD0",
      12,
      MemScheduler,
      Seq(
        uncertain(FuType.stu, "stu", writesInt = false, writesFp = false),
        uncertain(FuType.mou, "mou", writesInt = false, writesFp = false),
      ),
      intReads = Seq(Some(ReadPort(5, 2)), None, None),
      fpReads  = Seq(Some(ReadPort(5, 0)), None, None),
      memRole  = Some(StoreData),
    ),
  )

  val memFeedbackExus: Seq[ExuParams]    = memExus.filter(_.needsMemFeedback)
  val loadExus: Seq[ExuParams]           = memExus.filter(_.isLoad)
  def loadLane(exuIdx: Int): Option[Int] = loadExus.indexWhere(_.exuIdx == exuIdx) match {
    case -1   => None
    case lane => Some(lane)
  }

  val allExus: Seq[ExuParams]    = intExus ++ fpExus ++ memExus
  val pcReadExus: Seq[ExuParams] = allExus.filter(_.hasAlu)
  val bjuExu: ExuParams          = {
    val branches = allExus.filter(_.hasRedirect)
    require(branches.size == 1 && pcReadExus.size == 3)
    branches.head
  }

  /** Busy-table slots need one bit per supported fixed writeback latency. */
  val wbBusyTableWidth: Int = {
    val latencies = allExus.flatMap(exu => exu.intWbLatencyMap.values ++ exu.fpWbLatencyMap.values)
    require(latencies.nonEmpty, "at least one fixed writeback latency is required")
    math.max(2, latencies.max + 1)
  }

  require(allExus.map(_.exuIdx).distinct.size == allExus.size, "ExeUnit indices must be unique")
  require(allExus.map(_.exuIdx) == allExus.indices, "ExeUnit indices must be contiguous and in port order")
  require(allExus.map(_.name).distinct.size == allExus.size, "ExeUnit names must be unique")

  def exuByIndex(idx: Int): ExuParams = allExus
    .find(_.exuIdx == idx)
    .getOrElse(
      throw new IllegalArgumentException(s"unknown exuIdx $idx")
    )

  def exuIdxOf(name: String): Int = allExus
    .find(_.name == name)
    .getOrElse(
      throw new IllegalArgumentException(s"unknown exu name $name")
    )
    .exuIdx

  // ---- IQ composition (order matches DispatchParams.iqList) ----
  // Only integer EXUs produce speculative integer-IQ wakeups. FEX0/FEX2 compare/classify/F2I results
  // write IntWB1/IntWB2 at fixed times but wake integer IQs only through actual writeback.
  // FEX0/FEX2 FP results remain speculative wakeup sources for FP IQs.
  private val intWakeSrc: Seq[Int] =
    allExus.filter(e => e.isIQWakeUpSource && e.writesInt && e.isIntExeUnit).map(_.exuIdx).sorted
  private val fpWakeSrc: Seq[Int]  =
    allExus.filter(e => e.isIQWakeUpSource && e.writesFp && e.isFpExeUnit).map(_.exuIdx).sorted
  private val memWakeSrc: Seq[Int] = memExus.filter(_.isLoad).map(_.exuIdx)

  // Loads wake integer consumers early; FP load consumers wait for actual writeback.
  private val intWakeAll: Seq[Int] = (intWakeSrc ++ memWakeSrc).distinct.sorted
  private val fpWakeAll: Seq[Int]  = fpWakeSrc
  // Memory operands may be integer or FP and must accept both wakeup domains.
  private val memWakeAll: Seq[Int] = (intWakeSrc ++ fpWakeSrc ++ memWakeSrc).distinct.sorted

  // Four-wide dispatch capacity baseline: Int 3x20 + Fp 2x16 + Mem 4x16 = 156 entries.
  // numEntries includes the two EnqEntries in each IQ; Dispatch parameters derive from this configuration.
  // Integer IQs pair ALU0/MUL0, ALU1/MUL1 and ALU2/BJU0 with disjoint read/write ports per IQ.
  val intScheduler: SchedulerParams = SchedulerParams(
    IntScheduler,
    Seq(
      IssueQueueParams(
        name               = "Int-IQ0",
        iqIdx              = 0,
        schdType           = IntScheduler,
        exus               = Seq(intExus(0), intExus(1)),
        numEntries         = 20,
        numEnq             = 2,
        wakeupSourceExuIdx = intWakeAll,
      ),
      IssueQueueParams(
        name               = "Int-IQ1",
        iqIdx              = 1,
        schdType           = IntScheduler,
        exus               = Seq(intExus(2), intExus(3)),
        numEntries         = 20,
        numEnq             = 2,
        wakeupSourceExuIdx = intWakeAll,
      ),
      IssueQueueParams(
        name               = "Int-IQ2",
        iqIdx              = 2,
        schdType           = IntScheduler,
        exus               = Seq(intExus(4), intExus(5)),
        numEntries         = 20,
        numEnq             = 2,
        wakeupSourceExuIdx = intWakeAll,
      ),
    ),
  )

  val fpScheduler: SchedulerParams = SchedulerParams(
    FpScheduler,
    Seq(
      IssueQueueParams(
        name               = "FP-IQ0",
        iqIdx              = 3,
        schdType           = FpScheduler,
        exus               = Seq(fpExus(0), fpExus(1)),
        numEntries         = 16,
        numEnq             = 2,
        wakeupSourceExuIdx = fpWakeAll,
      ),
      IssueQueueParams(
        name               = "FP-IQ1",
        iqIdx              = 4,
        schdType           = FpScheduler,
        exus               = Seq(fpExus(2)),
        numEntries         = 16,
        numEnq             = 2,
        wakeupSourceExuIdx = fpWakeAll,
      ),
    ),
  )

  val memScheduler: SchedulerParams = SchedulerParams(
    MemScheduler,
    Seq(
      IssueQueueParams(
        name               = "LDU0",
        iqIdx              = 5,
        schdType           = MemScheduler,
        exus               = Seq(memExus(0)),
        numEntries         = 16,
        numEnq             = 2,
        wakeupSourceExuIdx = intWakeAll,
      ),
      IssueQueueParams(
        name               = "LDU1",
        iqIdx              = 6,
        schdType           = MemScheduler,
        exus               = Seq(memExus(1)),
        numEntries         = 16,
        numEnq             = 2,
        wakeupSourceExuIdx = intWakeAll,
      ),
      IssueQueueParams(
        name               = "STA0",
        iqIdx              = 7,
        schdType           = MemScheduler,
        exus               = Seq(memExus(2)),
        numEntries         = 16,
        numEnq             = 2,
        wakeupSourceExuIdx = intWakeAll,
      ),
      // STD0 is fed by SchedulerMem from STA0, not by Dispatch.
      IssueQueueParams(
        name               = "STD0",
        iqIdx              = 8,
        schdType           = MemScheduler,
        exus               = Seq(memExus(3)),
        numEntries         = 16,
        numEnq             = 2,
        wakeupSourceExuIdx = memWakeAll,
      ),
    ),
  )

  val allSchedulers: Seq[SchedulerParams] = Seq(intScheduler, fpScheduler, memScheduler)

  val allIQs: Seq[IssueQueueParams] = allSchedulers.flatMap(_.iqs)

  require(allIQs.map(_.iqIdx).distinct.size == allIQs.size, "global IQ indices must be unique")
  require(allIQs.map(_.name).distinct.size == allIQs.size, "global IQ names must be unique")
  require(allIQs.flatMap(_.exus) == allExus, "IQ topology must cover each EXU once in port order")

  /** IQs directly enqueued by Dispatch, excluding replication destinations, in DispatchParams.iqList order. */
  val dispatchIQs: Seq[IssueQueueParams] = allSchedulers.flatMap(_.dispatchIQs)

  require(dispatchIQs.size == 8, "Dispatch expects 8 issue queues")
  require(
    dispatchIQs.map(_.name).mkString(",") == "Int-IQ0,Int-IQ1,Int-IQ2,FP-IQ0,FP-IQ1,LDU0,LDU1,STA0",
    "IQ order must match DispatchParams.iqList",
  )

  // ---- global counts ----
  // The bit order on this bus is shared by issue and Data0. Other producers
  // can never contribute to cancellation of a zero-latency forward.
  val zeroLatencySources           = allExus.filter(_.fuLatencyMap.values.exists(_ == 0)).map(_.exuIdx)
  require(zeroLatencySources.nonEmpty, "issue topology needs a zero-latency forward source")
  val nExu: Int                    = allExus.size
  require(allExus.count(_.splitUncertain) == 1, "one shared scalar issue owner is supported")
  val uncertainOwner: ExuParams    = allExus.find(_.splitUncertain).get
  val nUncertainGroups: Int        = uncertainOwner.uncertainGroups.size
  val loadPipelineWidth: Int       = loadExus.size
  // Each STA/STD exit has an independent ROB completion event, unrelated to the number of load lanes.
  val lsuCompletionWidth: Int      = memExus.count(_.isStore)
  val uncertainCompletionIdx: Int  = allExus.count(e => !e.isLoad && !e.isStore)
  val lsuResultCompletionBase: Int = uncertainCompletionIdx + 1
  val lsuEventCompletionBase: Int  = lsuResultCompletionBase + loadPipelineWidth
  val nCompletion: Int             = lsuEventCompletionBase + lsuCompletionWidth
  val uncertainIntWbPort: Int      = uncertainOwner.uncertainIntWbPort
  // Final LSU results own consecutive write ports after ordinary EXU and uncertain-completion ports.
  val lsuIntWbBase: Int            = allExus.flatMap(e => Seq(e.intWbPort, e.uncertainIntWbPort)).max + 1
  val lsuFpWbBase: Int             = allExus.map(_.fpWbPort).max + 1
  val nIntWb: Int                  = lsuIntWbBase + loadPipelineWidth
  val nFpWb: Int                   = lsuFpWbBase + loadPipelineWidth
  val nIntRd: Int                  = allExus.flatMap(_.intRdPorts).foldLeft(-1)(_ max _) + 1
  val nFpRd: Int                   = allExus.flatMap(_.fpRdPorts).foldLeft(-1)(_ max _) + 1
  val intWakeUpExuIdx: Seq[Int]    = intWakeSrc
  val fpWakeUpExuIdx: Seq[Int]     = fpWakeSrc
  val memWakeUpExuIdx: Seq[Int]    = memWakeSrc
  val nIntWakeUp: Int              = intWakeUpExuIdx.size
  val nFpWakeUp: Int               = fpWakeUpExuIdx.size
  val nMemWakeUp: Int              = memWakeUpExuIdx.size

  val maxEntries: Int      = allIQs.map(_.numEntries).max
  val iqValidNumWidth: Int = log2Ceil(maxEntries + 1)

  // data-path exus: everyone except pure memory units (they go to MemBlock).
  val datapathExus: Seq[ExuParams] = allExus.filterNot(e => e.isLoad || e.isStore)
  val memExuParams: Seq[ExuParams] = allExus.filter(e => e.isLoad || e.isStore)

  /** The merged completion port has no arbiter with ordinary EXU or reserved LSU writes. */
  def validateCompletionTopology(exus: Seq[ExuParams]): Unit = {
    val owners = exus.filter(_.splitUncertain)
    require(owners.size == 1, "one shared scalar issue owner is supported")
    val port   = owners.head.uncertainIntWbPort
    require(port >= 0 && port < nIntWb, "uncertain completion port out of range")
    require(exus.forall(_.intWbPort != port), "uncertain completion write port must be globally exclusive")
    require(port < lsuIntWbBase, "uncertain completion must not use reserved load write ports")
  }
  validateCompletionTopology(allExus)

  def validate(params: BundleParams): Unit = {
    require(nExu <= params.maxExuCount, "EXU topology exceeds source encoding capacity")
    require(loadPipelineWidth == params.loadPipelineWidth, "load dependency lanes differ from load topology")
    allSchedulers.foreach(_.validate(params))
  }

  def iqByName(name: String): IssueQueueParams = allIQs
    .find(_.name == name)
    .getOrElse(
      throw new IllegalArgumentException(s"unknown IQ $name")
    )
}
