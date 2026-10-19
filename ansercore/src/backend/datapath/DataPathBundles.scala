// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* DataPath interface bundles and static port mappings. Scheduler, EXU and WbDataPath communicate with DataPath
 * through these bundles. Port groups derive from IssueParams EXU configuration without adding hardware state.
 */
package ansercore.backend.datapath

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.{ExuParams, IssueHints, IssueParams}
import ansercore.backend.rename.RenameRedirect

/** Physical PRF read port and priority assigned to one source slot of an EXU. */
final case class ReadPortMember(exuIdx: Int, srcIdx: Int, portIdx: Int, priority: Int)

object DataPathParams {

  /** Read-port members grouped by port and ordered by (priority, exuIdx, srcIdx). */
  def readPortGroups(
    portsOf:    ExuParams => Seq[Int],
    priorityOf: ExuParams => Seq[Int],
  ): Map[Int, Seq[ReadPortMember]] =
    IssueParams.allExus
      .flatMap { exu =>
        portsOf(exu).zip(priorityOf(exu)).zipWithIndex.collect {
          case ((port, priority), src) if port >= 0 =>
            ReadPortMember(exu.exuIdx, src, port, priority)
        }
      }
      .groupBy(_.portIdx)
      .view
      .mapValues(_.sortBy(m => (m.priority, m.exuIdx, m.srcIdx)))
      .toMap

  val intRdGroups: Map[Int, Seq[ReadPortMember]] = readPortGroups(_.intRdPorts, _.intRdPriority)
  val fpRdGroups: Map[Int, Seq[ReadPortMember]]  = readPortGroups(_.fpRdPorts, _.fpRdPriority)

  /** EXUs grouped by physical writeback port, with fixed (priority, exuIdx) ordering. */
  def wbGroups(
    portOf:     ExuParams => Int,
    priorityOf: ExuParams => Int,
  ): Map[Int, Seq[ExuParams]] =
    IssueParams.allExus
      .filter(exu => portOf(exu) >= 0)
      .groupBy(portOf)
      .view
      .mapValues(_.sortBy(exu => (priorityOf(exu), exu.exuIdx)))
      .toMap

  val intWbGroups: Map[Int, Seq[ExuParams]] = wbGroups(_.intWbPort, _.intWbPriority)
  val fpWbGroups: Map[Int, Seq[ExuParams]]  = wbGroups(_.fpWbPort, _.fpWbPriority)

  val nIntRd: Int = IssueParams.nIntRd
  val nFpRd: Int  = IssueParams.nFpRd
  val nIntWb: Int = IssueParams.nIntWb
  val nFpWb: Int  = IssueParams.nFpWb
}

/** Read-only DataPath performance counters for bring-up and tuning, excluded from functional handshakes. */
class DataPathPerf(val params: BundleParams = BundleParams()) extends Bundle {
  val intRdConflict        = Vec(IssueParams.nIntRd, UInt(32.W))
  val fpRdConflict         = Vec(IssueParams.nFpRd, UInt(32.W))
  val data0BlockForward    = UInt(32.W)
  val data0BlockLoad       = UInt(32.W)
  val data0BlockTotal      = UInt(32.W)
  val readPriorityAttempts = UInt(32.W)
  val regCacheMiss         = UInt(32.W)
  val data0BlockRead       = UInt(32.W)
  val data0BlockWb         = UInt(32.W)
  val intWbConflict        = Vec(IssueParams.nIntWb, UInt(32.W))
  val fpWbConflict         = Vec(IssueParams.nFpWb, UInt(32.W))
}

/** Responses and cancellations returned to Scheduler. Cache fills bypass this interface. */
class DataPathToIqIO(val params: BundleParams = BundleParams()) extends Bundle {
  val data0Resp   = Vec(IssueParams.nExu, Valid(new IssueEntryResponse(params)))
  val data1Resp   = Vec(IssueParams.nExu, Valid(new IssueEntryResponse(params)))
  val data0Cancel = Vec(IssueParams.nExu, Bool())
}

class DataPathIO(val params: BundleParams = BundleParams(), predecoded: Boolean = false) extends Bundle {
  val ldCancel = Input(Vec(params.loadPipelineWidth, new LoadCancel))
  val flush    = Flipped(Valid(new RenameRedirect(params)))

  val hints  = Option.when(predecoded)(Input(Vec(IssueParams.nExu, new IssueHints)))
  val fromIQ = MixedVec(
    IssueParams.allExus.map(e =>
      Flipped(
        Decoupled(
          new IssueQueueIssueBundle(
            IssueQueueParams(IssueParams.maxEntries, Seq.empty),
            ExecutionUnitParams(numRegSrc = params.numSrc),
            params,
            e.issueTransportShape,
          )
        )
      )
    )
  )

  val intSelect    = Option.when(predecoded)(Input(Vec(IssueParams.nIntWb, RegFileSelection.integer)))
  val intWriteBack = Vec(IssueParams.nIntWb, Flipped(new RegisterWriteBundle(params.physicalRegWidth, params.xlen)))
  val fpWriteBack  = Vec(IssueParams.nFpWb, Flipped(new RegisterWriteBundle(params.physicalRegWidth, params.xlen)))

  val wbBusyTableWrite = Vec(IssueParams.nExu, Input(new WbFuBusyTableWriteBundle(IssueParams.wbBusyTableWidth)))
  val wbBusyTableRead  = Vec(IssueParams.nExu, Output(new WbFuBusyTableReadBundle(IssueParams.wbBusyTableWidth)))

  val pcRead    = Flipped(Vec(3, new PcTargetReadPort(params)))
  val bjuPcRead = Flipped(new BjuPcReadPort(params))

  val toIq = new DataPathToIqIO(params)

  /** Destination metadata forwarded through Backend/CtrlBlock to Dispatch to filter same-cycle zero-latency wakeups. */
  val data0CancelToDispatch = Output(Vec(IssueParams.nExu, new CancelSignal(params)))

  /** data1 output carries PRF data and control; BypassNetwork selects the data source. */
  val toBypassNetwork =
    Vec(IssueParams.nExu, Decoupled(new ExuInput(params, ExecutionUnitParams(numRegSrc = params.numSrc))))

  /** RegCache read data, present only when enableRegCache is set. */
  val rcData =
    Option.when(params.enableRegCache)(Output(Vec(IssueParams.nExu, Vec(params.numSrc, UInt(params.xlen.W)))))

  val rcFill  =
    Option.when(params.enableRegCache)(Output(Vec(IssueParams.nIntWb, Valid(new RegCacheFill(params)))))
  val rcAlloc =
    Option.when(params.enableRegCache)(Input(Vec(params.renameWidth, Valid(UInt(params.physicalRegWidth.W)))))

  val perf = Output(new DataPathPerf(params))
}
