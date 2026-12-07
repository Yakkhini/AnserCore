/* Static issue-domain configuration for Int, Fp and Mem Schedulers; IQ entries/enqueue/dequeue ports; and ExeUnit
 * FuTypes, latencies and PRF/writeback ports. Excludes vector, virtualization, SSIT and store-set prediction.
 * OthersEntry consists only of ComplexEntries. Each IQ has two enqueue ports; MemScheduler duplicates STA0 into
 * STD0 in the same cycle without a Dispatch port.
 */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._

/** Static IQ/EXU role; store address and data share fuType but are distinct ports. */
sealed trait AnsMemRole
case object AnsLoad         extends AnsMemRole
case object AnsStoreAddress extends AnsMemRole
case object AnsStoreData    extends AnsMemRole

sealed trait AnsSchedulerType
case object AnsIntScheduler extends AnsSchedulerType
case object AnsFpScheduler  extends AnsSchedulerType
case object AnsMemScheduler extends AnsSchedulerType

/** FU latency model: fixed latency uses busy tables and speculative wakeup; uncertain latency wakes only through
  * writeback.
  */
sealed trait AnsFuLatency {
  def value: Option[Int]
}

final case class AnsCertainLatency(cycles: Int) extends AnsFuLatency {
  require(cycles >= 0, "fixed latency must be non-negative")
  def value: Option[Int] = Some(cycles)
}

case object AnsUncertainLatency extends AnsFuLatency {
  def value: Option[Int] = None
}

final case class AnsFuConfig(
  name:        String,
  fuType:      Int,
  latency:     AnsFuLatency,
  writesIntRf: Boolean = true,
  writesFpRf:  Boolean = false,
) {
  require(
    fuType > 0 && fuType < (1 << FuType.width) && Integer.bitCount(fuType) == 1,
    s"$name FU type must be a supported one-hot encoding",
  )
}

/** Static ExeUnit properties. intRdPorts/fpRdPorts map source slots to PRF read ports (-1 means unused).
  * intWbPort/fpWbPort identify writeback ports, with -1 meaning no writeback.
  */
final case class AnsExuParams(
  name:               String,
  exuIdx:             Int,
  schdType:           AnsSchedulerType,
  fuConfigs:          Seq[AnsFuConfig],
  intRdPorts:         Seq[Int],
  intRdPriority:      Seq[Int]           = Seq.fill(3)(0),
  fpRdPorts:          Seq[Int],
  fpRdPriority:       Seq[Int]           = Seq.fill(3)(0),
  intWbPort:          Int                = -1,
  intWbPriority:      Int                = 0,
  uncertainIntWbPort: Int                = -1,
  fpWbPort:           Int                = -1,
  fpWbPriority:       Int                = 0,
  numRegSrc:          Int                = 3,
  memRole:            Option[AnsMemRole] = None,
  hasRedirect:        Boolean            = false,
  needPc:             Boolean            = false,
) {
  require(fuConfigs.nonEmpty, s"$name must contain at least one FU")
  require(exuIdx >= 0, s"$name EXU index must be non-negative")
  require(numRegSrc > 0, s"$name must have at least one source slot")
  require(fuConfigs.map(_.fuType).distinct.size == fuConfigs.size, s"$name FU types must be unique")
  require(intRdPorts.length == numRegSrc && fpRdPorts.length == numRegSrc, s"$name read-port count mismatch")
  require(intRdPriority.length == numRegSrc && fpRdPriority.length == numRegSrc, s"$name read-priority count mismatch")
  require((intRdPorts ++ fpRdPorts).forall(_ >= -1), s"$name read ports must be -1 or non-negative")
  require((intRdPriority ++ fpRdPriority).forall(_ >= 0), s"$name read priorities must be non-negative")
  require(uncertainIntWbPort >= -1, s"$name uncertain completion port must be -1 or non-negative")
  require(intWbPort >= -1 && fpWbPort >= -1, s"$name writeback ports must be -1 or non-negative")
  require(intWbPriority >= 0 && fpWbPriority >= 0, s"$name writeback priorities must be non-negative")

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
    require(memRole.isEmpty || schdType == AnsMemScheduler, s"$name memory role requires MemScheduler")
    require(memRole.isEmpty || !hasCertainFu, s"$name memory wakeup is driven by LSU, not fixed latency")
    require(exuIdx < params.maxExuCount, s"$name EXU index exceeds source encoding capacity")
    require(numRegSrc == params.numSrc, s"$name source count differs from BundleParams")
    require(fuLatencyMap.values.forall(_ <= params.maxLatency), s"$name latency exceeds busy-table capacity")
    require(
      !(hasUncertainFu && fuLatencyMap.values.exists(_ == 0)),
      s"$name cannot mix an uncertain FU with a fixed lat0 FU",
    )
    require(uncertainIntWbPort < AnsIssueParams.nIntWb, s"$name uncertain completion port out of range")
    require(!splitUncertain || uncertainIntWbPort != intWbPort, s"$name completion paths must use separate write ports")
    require(intWbPort < AnsIssueParams.nIntWb && fpWbPort < AnsIssueParams.nFpWb, s"$name writeback port out of range")
    require(
      intRdPorts.forall(_ < AnsIssueParams.nIntRd) && fpRdPorts.forall(_ < AnsIssueParams.nFpRd),
      s"$name read port out of range",
    )
  }

  def isLoad: Boolean           = memRole.contains(AnsLoad)
  def isStore: Boolean          = memRole.exists(r => r == AnsStoreAddress || r == AnsStoreData)
  def needsMemFeedback: Boolean = memRole.exists(_ != AnsStoreData)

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

  private def fixedLatencyMap(configs: Seq[AnsFuConfig]): Map[Int, Int] =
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
    fp     = schdType == AnsFpScheduler,
    atomic = fuTypes.contains(FuType.mou) && !memRole.contains(AnsStoreData),
    mem    = schdType == AnsMemScheduler,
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

  def isIntExeUnit: Boolean = schdType == AnsIntScheduler
  def isFpExeUnit: Boolean  = schdType == AnsFpScheduler
  def isMemExeUnit: Boolean = schdType == AnsMemScheduler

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
final case class AnsIssueQueueParams(
  name:               String,
  iqIdx:              Int,
  schdType:           AnsSchedulerType,
  exus:               Seq[AnsExuParams],
  numEntries:         Int,
  numEnq:             Int,
  wakeupSourceExuIdx: Seq[Int],
  isFp:               Boolean,
  isMem:              Boolean,
) {
  require(exus.nonEmpty, s"$name must have at least one dequeue port")
  require(numEntries > numEnq, s"$name needs at least one OthersEntry")
  require(numEnq >= 1 && numEnq <= 2, s"$name enq width is 1 or 2")
  require(exus.size <= 2, s"$name supports at most two dequeue ports")
  require(iqIdx >= 0, s"$name IQ index must be non-negative")
  require(exus.map(_.exuIdx).distinct.size == exus.size, s"$name EXU indices must be unique")
  require(exus.forall(_.schdType == schdType), s"$name EXUs must belong to the same scheduler type")
  require(
    isFp == (schdType == AnsFpScheduler) && isMem == (schdType == AnsMemScheduler),
    s"$name domain flags disagree with scheduler type",
  )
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

  def needsMemFeedback: Boolean = exus.exists(_.needsMemFeedback)

  def numDeq: Int = exus.size

  def validate(params: BundleParams): Unit = {
    exus.foreach(_.validate(params))
    require(numEntries <= AnsIssueParams.maxEntries, s"$name entry count exceeds issue-bundle capacity")
    require(
      wakeupSourceExuIdx.forall(idx =>
        idx < params.maxExuCount && AnsIssueParams.allExus.exists(e => e.exuIdx == idx && e.isIQWakeUpSource)
      ),
      s"$name references an unavailable IQ wakeup source",
    )
  }

  def fuTypes: Seq[Int] = exus.flatMap(_.fuTypes).distinct

  def numOthers: Int = numEntries - numEnq

  def intRdPorts: Seq[Int] = exus.flatMap(_.intRdPorts).filter(_ >= 0).distinct.sorted

  def fpRdPorts: Seq[Int] = exus.flatMap(_.fpRdPorts).filter(_ >= 0).distinct.sorted

  /** Queue dimensions retained for wakeup topology; selected-entry addresses stay inside the IQ. */
  def issueBundleParams: IssueQueueParams =
    IssueQueueParams(numEntries = AnsIssueParams.maxEntries, wakeupSourceExuIdx = wakeupSourceExuIdx)

  /** Each IQ observes all integer and FP writeback ports and filters domains by srcType. */
  def wbWakeUpCount: Int = AnsIssueParams.nIntWb + AnsIssueParams.nFpWb

  /** Whether a dequeue port accepts a fuType. */
  def portAccepts(deqIdx: Int, fuType: UInt): Bool = {
    val bits = exus(deqIdx).fuTypes.map(t => fuType === t.U)
    bits.reduce(_ || _)
  }
}

/** A Scheduler consists of a group of IQs. */
final case class AnsSchedulerParams(
  schdType: AnsSchedulerType,
  iqs:      Seq[AnsIssueQueueParams],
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
  val dispatchIQs: Seq[AnsIssueQueueParams] = iqs.filterNot(_.name == "STD0")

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

  def exus: Seq[AnsExuParams] = iqs.flatMap(_.exus)

  /** IQ wakeup sources received by this Scheduler, ordered by global exuIdx. */
  def wakeupInExuIdx: Seq[Int] = iqs.flatMap(_.wakeupSourceExuIdx).distinct.sorted

  /** IQ wakeup sources produced by this Scheduler. */
  def wakeupOutExuIdx: Seq[Int] = exus.filter(_.isIQWakeUpSource).map(_.exuIdx).sorted

  def iqIdxInScheduler(iqIdx: Int): Int = iqs.indexWhere(_.iqIdx == iqIdx)
}

/** Single source of backend issue-domain topology. */
object AnsIssueParams {
  private def fixed(
    fuType:    Int,
    cycles:    Int,
    name:      String,
    writesInt: Boolean = true,
    writesFp:  Boolean = false,
  ): AnsFuConfig =
    AnsFuConfig(name, fuType, AnsCertainLatency(cycles), writesIntRf = writesInt, writesFpRf = writesFp)

  private def uncertain(
    fuType:    Int,
    name:      String,
    writesInt: Boolean = true,
    writesFp:  Boolean = false,
  ): AnsFuConfig =
    AnsFuConfig(name, fuType, AnsUncertainLatency, writesIntRf = writesInt, writesFpRf = writesFp)

  private def exu(
    name:                             String,
    exuIdx:                           Int,
    schdType:                         AnsSchedulerType,
    fuConfigs:                        Seq[AnsFuConfig],
    intRdPorts:                       Seq[Int]           = Seq(-1, -1, -1),
    intRdPriority:                    Seq[Int]           = Seq(0, 0, 0),
    fpRdPorts:                        Seq[Int]           = Seq(-1, -1, -1),
    fpRdPriority:                     Seq[Int]           = Seq(0, 0, 0),
    intWbPort:                        Int                = -1,
    intWbPriority:                    Int                = 0,
    uncertainIntWbPort:               Int                = -1,
    fpWbPort:                         Int                = -1,
    fpWbPriority:                     Int                = 0,
    memRole:                          Option[AnsMemRole] = None,
    hasRedirect:                      Boolean            = false,
    needPc:                           Boolean            = false,
  ): AnsExuParams =
    AnsExuParams(
      name               = name,
      exuIdx             = exuIdx,
      schdType           = schdType,
      fuConfigs          = fuConfigs,
      intRdPorts         = intRdPorts,
      intRdPriority      = intRdPriority,
      fpRdPorts          = fpRdPorts,
      fpRdPriority       = fpRdPriority,
      intWbPort          = intWbPort,
      intWbPriority      = intWbPriority,
      uncertainIntWbPort = uncertainIntWbPort,
      fpWbPort           = fpWbPort,
      fpWbPriority       = fpWbPriority,
      memRole            = memRole,
      hasRedirect        = hasRedirect,
      needPc             = needPc,
    )

  // Global ExeUnit order follows the issue-port order below.  Keep it stable:
  // Scheduler wakeup vectors and DataPath bypass data are indexed by exuIdx.
  val intExus: Seq[AnsExuParams] = Seq(
    exu(
      "ALU0",
      0,
      AnsIntScheduler,
      Seq(fixed(FuType.alu, 0, "alu")),
      intRdPorts         = Seq(0, 1, -1),
      intRdPriority      = Seq(0, 0, 0),
      intWbPort          = 0,
      intWbPriority      = 0,
    ),
    exu(
      "MUL0",
      1,
      AnsIntScheduler,
      Seq(
        fixed(FuType.mul, 2, "mul"),
        fixed(FuType.bku, 2, "bku"),
        uncertain(FuType.div, "div"),
        uncertain(FuType.csr, "csr"),
        uncertain(FuType.fence, "fence", writesInt = false),
      ),
      intRdPorts         = Seq(4, 5, -1),
      intRdPriority      = Seq(1, 1, 0),
      intWbPort          = 1,
      intWbPriority      = 1,
      uncertainIntWbPort = 3,
    ),
    exu(
      "ALU1",
      2,
      AnsIntScheduler,
      Seq(fixed(FuType.alu, 0, "alu")),
      intRdPorts         = Seq(2, 3, -1),
      intRdPriority      = Seq(0, 0, 0),
      intWbPort          = 1,
      intWbPriority      = 0,
    ),
    exu(
      "MUL1",
      3,
      AnsIntScheduler,
      Seq(
        fixed(FuType.mul, 2, "mul"),
        fixed(FuType.bku, 2, "bku"),
      ),
      intRdPorts         = Seq(0, 1, -1),
      intRdPriority      = Seq(1, 1, 0),
      intWbPort          = 2,
      intWbPriority      = 1,
    ),
    exu(
      "ALU2",
      4,
      AnsIntScheduler,
      Seq(fixed(FuType.alu, 0, "alu")),
      intRdPorts         = Seq(4, 5, -1),
      intRdPriority      = Seq(0, 0, 0),
      intWbPort          = 2,
      intWbPriority      = 0,
    ),
    exu(
      "BJU0",
      5,
      AnsIntScheduler,
      Seq(fixed(FuType.brh, 0, "brh"), fixed(FuType.jmp, 0, "jmp")),
      intRdPorts         = Seq(2, 3, -1),
      intRdPriority      = Seq(1, 1, 0),
      intWbPort          = 0,
      intWbPriority      = 1,
      hasRedirect        = true,
      needPc             = true,
    ),
  )

  val fpExus: Seq[AnsExuParams] = Seq(
    exu(
      "FEX0",
      6,
      AnsFpScheduler,
      Seq(
        fixed(FuType.falu, 1, "falu", writesInt = true, writesFp  = true),
        fixed(FuType.fmac, 3, "fmac", writesInt = false, writesFp = true),
        fixed(FuType.fcvt, 2, "fcvt", writesInt = true, writesFp  = true),
      ),
      intRdPorts    = Seq(0, -1, -1),
      intRdPriority = Seq(2, 0, 0),
      fpRdPorts     = Seq(0, 1, 2),
      fpRdPriority  = Seq(0, 0, 0),
      intWbPort     = 1,
      intWbPriority = 2,
      fpWbPort      = 0,
      fpWbPriority  = 0,
    ),
    exu(
      "FEX1",
      7,
      AnsFpScheduler,
      Seq(uncertain(FuType.fdiv, "fdiv", writesInt = false, writesFp = true)),
      fpRdPorts     = Seq(3, 4, -1),
      fpRdPriority  = Seq(0, 0, 0),
      fpWbPort      = 1,
      fpWbPriority  = 0,
    ),
    exu(
      "FEX2",
      8,
      AnsFpScheduler,
      Seq(
        fixed(FuType.falu, 1, "falu", writesInt = true, writesFp  = true),
        fixed(FuType.fmac, 3, "fmac", writesInt = false, writesFp = true),
      ),
      fpRdPorts     = Seq(0, 1, 2),
      fpRdPriority  = Seq(1, 1, 1),
      intWbPort     = 2,
      intWbPriority = 3,
      fpWbPort      = 2,
      fpWbPriority  = 0,
    ),
  )

  // Load/store requests leave Backend through mem.request. LSU result ports are separate
  // from execution feedback and from the fixed-latency EXU write-port reservations.
  val memExus: Seq[AnsExuParams] = Seq(
    exu(
      "LDU0",
      9,
      AnsMemScheduler,
      Seq(uncertain(FuType.ldu, "ldu", writesInt = true, writesFp = true)),
      intRdPorts    = Seq(6, -1, -1),
      intRdPriority = Seq(0, 0, 0),
      memRole       = Some(AnsLoad),
    ),
    exu(
      "LDU1",
      10,
      AnsMemScheduler,
      Seq(uncertain(FuType.ldu, "ldu", writesInt = true, writesFp = true)),
      intRdPorts    = Seq(7, -1, -1),
      intRdPriority = Seq(0, 0, 0),
      memRole       = Some(AnsLoad),
    ),
    exu(
      "STA0",
      11,
      AnsMemScheduler,
      Seq(
        uncertain(FuType.stu, "stu", writesInt = false, writesFp = false),
        uncertain(FuType.mou, "mou", writesInt = false, writesFp = false),
      ),
      intRdPorts    = Seq(3, -1, -1),
      intRdPriority = Seq(2, 0, 0),
      memRole       = Some(AnsStoreAddress),
    ),
    exu(
      "STD0",
      12,
      AnsMemScheduler,
      Seq(
        uncertain(FuType.stu, "stu", writesInt = false, writesFp = false),
        uncertain(FuType.mou, "mou", writesInt = false, writesFp = false),
      ),
      intRdPorts    = Seq(5, -1, -1),
      intRdPriority = Seq(2, 0, 0),
      fpRdPorts     = Seq(5, -1, -1),
      fpRdPriority  = Seq(0, 0, 0),
      memRole       = Some(AnsStoreData),
    ),
  )

  val memFeedbackExus: Seq[AnsExuParams] = memExus.filter(_.needsMemFeedback)
  val loadExus: Seq[AnsExuParams]        = memExus.filter(_.isLoad)
  def loadLane(exuIdx: Int): Option[Int] = loadExus.indexWhere(_.exuIdx == exuIdx) match {
    case -1   => None
    case lane => Some(lane)
  }

  val allExus: Seq[AnsExuParams] = intExus ++ fpExus ++ memExus

  /** Busy-table slots need one bit per supported fixed writeback latency. */
  val wbBusyTableWidth: Int = {
    val latencies = allExus.flatMap(exu => exu.intWbLatencyMap.values ++ exu.fpWbLatencyMap.values)
    require(latencies.nonEmpty, "at least one fixed writeback latency is required")
    math.max(2, latencies.max + 1)
  }

  require(allExus.map(_.exuIdx).distinct.size == allExus.size, "ExeUnit indices must be unique")
  require(allExus.map(_.exuIdx) == allExus.indices, "ExeUnit indices must be contiguous and in port order")
  require(allExus.map(_.name).distinct.size == allExus.size, "ExeUnit names must be unique")

  def exuByIndex(idx: Int): AnsExuParams = allExus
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

  // ---- IQ composition (order matches AnsDispatchParams.iqList) ----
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
  val intScheduler: AnsSchedulerParams = AnsSchedulerParams(
    AnsIntScheduler,
    Seq(
      AnsIssueQueueParams(
        name               = "Int-IQ0",
        iqIdx              = 0,
        schdType           = AnsIntScheduler,
        exus               = Seq(intExus(0), intExus(1)),
        numEntries         = 20,
        numEnq             = 2,
        wakeupSourceExuIdx = intWakeAll,
        isFp               = false,
        isMem              = false,
      ),
      AnsIssueQueueParams(
        name               = "Int-IQ1",
        iqIdx              = 1,
        schdType           = AnsIntScheduler,
        exus               = Seq(intExus(2), intExus(3)),
        numEntries         = 20,
        numEnq             = 2,
        wakeupSourceExuIdx = intWakeAll,
        isFp               = false,
        isMem              = false,
      ),
      AnsIssueQueueParams(
        name               = "Int-IQ2",
        iqIdx              = 2,
        schdType           = AnsIntScheduler,
        exus               = Seq(intExus(4), intExus(5)),
        numEntries         = 20,
        numEnq             = 2,
        wakeupSourceExuIdx = intWakeAll,
        isFp               = false,
        isMem              = false,
      ),
    ),
  )

  val fpScheduler: AnsSchedulerParams = AnsSchedulerParams(
    AnsFpScheduler,
    Seq(
      AnsIssueQueueParams(
        name               = "FP-IQ0",
        iqIdx              = 3,
        schdType           = AnsFpScheduler,
        exus               = Seq(fpExus(0), fpExus(1)),
        numEntries         = 16,
        numEnq             = 2,
        wakeupSourceExuIdx = fpWakeAll,
        isFp               = true,
        isMem              = false,
      ),
      AnsIssueQueueParams(
        name               = "FP-IQ1",
        iqIdx              = 4,
        schdType           = AnsFpScheduler,
        exus               = Seq(fpExus(2)),
        numEntries         = 16,
        numEnq             = 2,
        wakeupSourceExuIdx = fpWakeAll,
        isFp               = true,
        isMem              = false,
      ),
    ),
  )

  val memScheduler: AnsSchedulerParams = AnsSchedulerParams(
    AnsMemScheduler,
    Seq(
      AnsIssueQueueParams(
        name               = "LDU0",
        iqIdx              = 5,
        schdType           = AnsMemScheduler,
        exus               = Seq(memExus(0)),
        numEntries         = 16,
        numEnq             = 2,
        wakeupSourceExuIdx = memWakeAll,
        isFp               = false,
        isMem              = true,
      ),
      AnsIssueQueueParams(
        name               = "LDU1",
        iqIdx              = 6,
        schdType           = AnsMemScheduler,
        exus               = Seq(memExus(1)),
        numEntries         = 16,
        numEnq             = 2,
        wakeupSourceExuIdx = memWakeAll,
        isFp               = false,
        isMem              = true,
      ),
      AnsIssueQueueParams(
        name               = "STA0",
        iqIdx              = 7,
        schdType           = AnsMemScheduler,
        exus               = Seq(memExus(2)),
        numEntries         = 16,
        numEnq             = 2,
        wakeupSourceExuIdx = memWakeAll,
        isFp               = false,
        isMem              = true,
      ),
      // STD0 is fed by AnsSchedulerMem from STA0, not by Dispatch.
      AnsIssueQueueParams(
        name               = "STD0",
        iqIdx              = 8,
        schdType           = AnsMemScheduler,
        exus               = Seq(memExus(3)),
        numEntries         = 16,
        numEnq             = 2,
        wakeupSourceExuIdx = memWakeAll,
        isFp               = false,
        isMem              = true,
      ),
    ),
  )

  val allSchedulers: Seq[AnsSchedulerParams] = Seq(intScheduler, fpScheduler, memScheduler)

  val allIQs: Seq[AnsIssueQueueParams] = allSchedulers.flatMap(_.iqs)

  require(allIQs.map(_.iqIdx).distinct.size == allIQs.size, "global IQ indices must be unique")
  require(allIQs.map(_.name).distinct.size == allIQs.size, "global IQ names must be unique")
  require(allIQs.flatMap(_.exus) == allExus, "IQ topology must cover each EXU once in port order")

  /** IQs directly enqueued by Dispatch, excluding replication destinations, in AnsDispatchParams.iqList order. */
  val dispatchIQs: Seq[AnsIssueQueueParams] = allSchedulers.flatMap(_.dispatchIQs)

  require(dispatchIQs.size == 8, "Dispatch expects 8 issue queues")
  require(
    dispatchIQs.map(_.name).mkString(",") == "Int-IQ0,Int-IQ1,Int-IQ2,FP-IQ0,FP-IQ1,LDU0,LDU1,STA0",
    "IQ order must match AnsDispatchParams.iqList",
  )

  // ---- global counts ----
  val nExu: Int                    = allExus.size
  require(allExus.count(_.splitUncertain) == 1, "one shared scalar issue owner is supported")
  val uncertainOwner: AnsExuParams = allExus.find(_.splitUncertain).get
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
  val datapathExus: Seq[AnsExuParams] = allExus.filterNot(e => e.isLoad || e.isStore)
  val memExuParams: Seq[AnsExuParams] = allExus.filter(e => e.isLoad || e.isStore)

  /** The merged completion port has no arbiter with ordinary EXU or reserved LSU writes. */
  def validateCompletionTopology(exus: Seq[AnsExuParams]): Unit = {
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

  def iqByName(name: String): AnsIssueQueueParams = allIQs
    .find(_.name == name)
    .getOrElse(
      throw new IllegalArgumentException(s"unknown IQ $name")
    )
}
