/* DataPath interface bundles and static port mappings. Scheduler, EXU and WbDataPath communicate with DataPath
 * through these bundles. Port groups derive from AnsIssueParams EXU configuration without adding hardware state.
 */
package ansercore.backend.datapath

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.{AnsExuParams, AnsIssueParams}
import ansercore.backend.rename.AnsRenameRedirect

/** Physical PRF read port and priority assigned to one source slot of an EXU. */
final case class AnsReadPortMember(exuIdx: Int, srcIdx: Int, portIdx: Int, priority: Int)

object AnsDataPathParams {

  /** Read-port members grouped by port and ordered by (priority, exuIdx, srcIdx). */
  def readPortGroups(
    portsOf:    AnsExuParams => Seq[Int],
    priorityOf: AnsExuParams => Seq[Int],
  ): Map[Int, Seq[AnsReadPortMember]] =
    AnsIssueParams.allExus
      .flatMap { exu =>
        portsOf(exu).zip(priorityOf(exu)).zipWithIndex.collect {
          case ((port, priority), src) if port >= 0 =>
            AnsReadPortMember(exu.exuIdx, src, port, priority)
        }
      }
      .groupBy(_.portIdx)
      .view
      .mapValues(_.sortBy(m => (m.priority, m.exuIdx, m.srcIdx)))
      .toMap

  val intRdGroups: Map[Int, Seq[AnsReadPortMember]] = readPortGroups(_.intRdPorts, _.intRdPriority)
  val fpRdGroups: Map[Int, Seq[AnsReadPortMember]]  = readPortGroups(_.fpRdPorts, _.fpRdPriority)

  /** EXUs grouped by physical writeback port, with fixed (priority, exuIdx) ordering. */
  def wbGroups(
    portOf:     AnsExuParams => Int,
    priorityOf: AnsExuParams => Int,
  ): Map[Int, Seq[AnsExuParams]] =
    AnsIssueParams.allExus
      .filter(exu => portOf(exu) >= 0)
      .groupBy(portOf)
      .view
      .mapValues(_.sortBy(exu => (priorityOf(exu), exu.exuIdx)))
      .toMap

  val intWbGroups: Map[Int, Seq[AnsExuParams]] = wbGroups(_.intWbPort, _.intWbPriority)
  val fpWbGroups: Map[Int, Seq[AnsExuParams]]  = wbGroups(_.fpWbPort, _.fpWbPriority)

  val nIntRd: Int = AnsIssueParams.nIntRd
  val nFpRd: Int  = AnsIssueParams.nFpRd
  val nIntWb: Int = AnsIssueParams.nIntWb
  val nFpWb: Int  = AnsIssueParams.nFpWb
}

/** Read-only DataPath performance counters for bring-up and tuning, excluded from functional handshakes. */
class AnsDataPathPerf(val params: BundleParams = BundleParams()) extends Bundle {
  val intRdConflict        = Vec(AnsIssueParams.nIntRd, UInt(32.W))
  val fpRdConflict         = Vec(AnsIssueParams.nFpRd, UInt(32.W))
  val data0BlockForward    = UInt(32.W)
  val data0BlockLoad       = UInt(32.W)
  val data0BlockTotal      = UInt(32.W)
  val readPriorityAttempts = UInt(32.W)
  val regCacheMiss         = UInt(32.W)
  val data0BlockRead       = UInt(32.W)
  val data0BlockWb         = UInt(32.W)
  val intWbConflict        = Vec(AnsIssueParams.nIntWb, UInt(32.W))
  val fpWbConflict         = Vec(AnsIssueParams.nFpWb, UInt(32.W))
}

/** Responses and cancellations returned to Scheduler. Cache fills bypass this interface. */
class AnsDataPathToIqIO(val params: BundleParams = BundleParams()) extends Bundle {
  val data0Resp   = Vec(AnsIssueParams.nExu, Valid(new IssueEntryResponse(params)))
  val data1Resp   = Vec(AnsIssueParams.nExu, Valid(new IssueEntryResponse(params)))
  val data0Cancel = Vec(AnsIssueParams.nExu, Bool())
}

class AnsDataPathIO(val params: BundleParams = BundleParams()) extends Bundle {
  val ldCancel = Input(Vec(params.loadPipelineWidth, new LoadCancel))
  val flush    = Flipped(Valid(new AnsRenameRedirect(params)))

  val fromIQ = MixedVec(
    AnsIssueParams.allExus.map(e =>
      Flipped(
        Decoupled(
          new IssueQueueIssueBundle(
            IssueQueueParams(AnsIssueParams.maxEntries, Seq.empty),
            ExecutionUnitParams(numRegSrc = params.numSrc),
            params,
            e.issueTransportShape,
          )
        )
      )
    )
  )

  val intWriteBack = Vec(AnsIssueParams.nIntWb, Flipped(new RegisterWriteBundle(params.physicalRegWidth, params.xlen)))
  val fpWriteBack  = Vec(AnsIssueParams.nFpWb, Flipped(new RegisterWriteBundle(params.physicalRegWidth, params.xlen)))

  val wbBusyTableWrite = Vec(AnsIssueParams.nExu, Input(new WbFuBusyTableWriteBundle(AnsIssueParams.wbBusyTableWidth)))
  val wbBusyTableRead  = Vec(AnsIssueParams.nExu, Output(new WbFuBusyTableReadBundle(AnsIssueParams.wbBusyTableWidth)))

  val pcRead    = Flipped(Vec(3, new AnsPcTargetReadPort(params)))
  val bjuPcRead = Flipped(new AnsBjuPcReadPort(params))

  val toIq = new AnsDataPathToIqIO(params)

  /** Destination metadata forwarded through Backend/CtrlBlock to Dispatch to filter same-cycle zero-latency wakeups. */
  val data0CancelToDispatch = Output(Vec(AnsIssueParams.nExu, new CancelSignal(params)))

  /** data1 output carries PRF data and control; BypassNetwork selects the data source. */
  val toBypassNetwork =
    Vec(AnsIssueParams.nExu, Decoupled(new ExuInput(params, ExecutionUnitParams(numRegSrc = params.numSrc))))

  /** RegCache read data, present only when enableRegCache is set. */
  val rcData =
    Option.when(params.enableRegCache)(Output(Vec(AnsIssueParams.nExu, Vec(params.numSrc, UInt(params.xlen.W)))))

  val rcFill  =
    Option.when(params.enableRegCache)(Output(Vec(AnsIssueParams.nIntWb, Valid(new AnsRegCacheFill(params)))))
  val rcAlloc =
    Option.when(params.enableRegCache)(Input(Vec(params.renameWidth, Valid(UInt(params.physicalRegWidth.W)))))

  val perf = Output(new AnsDataPathPerf(params))
}
