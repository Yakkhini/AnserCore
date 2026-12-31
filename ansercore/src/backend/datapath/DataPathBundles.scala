// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* DataPath interface bundles and static port mappings. Scheduler, EXU and WBDataPath communicate with DataPath
 * through these bundles. Port groups derive from IssueParams EXU configuration without adding hardware state.
 */
package ansercore.backend.datapath

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.{EXUParams, IssueHints, IssueParams}
import ansercore.backend.rename.RenameRedirect

/** Physical PRF read port and priority assigned to one source slot of an EXU. */
final case class ReadPortMember(exuIdx: Int, srcIdx: Int, portIdx: Int, priority: Int)

object DataPathParams {

  /** Read-port members grouped by port and ordered by (priority, exuIdx, srcIdx). */
  def readPortGroups(
    portsOf:    EXUParams => Seq[Int],
    priorityOf: EXUParams => Seq[Int],
  ): Map[Int, Seq[ReadPortMember]] =
    IssueParams.allEXUs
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
    portOf:     EXUParams => Int,
    priorityOf: EXUParams => Int,
  ): Map[Int, Seq[EXUParams]] =
    IssueParams.allEXUs
      .filter(exu => portOf(exu) >= 0)
      .groupBy(portOf)
      .view
      .mapValues(_.sortBy(exu => (priorityOf(exu), exu.exuIdx)))
      .toMap

  val intWBGroups: Map[Int, Seq[EXUParams]] = wbGroups(_.intWBPort, _.intWBPriority)
  val fpWBGroups: Map[Int, Seq[EXUParams]]  = wbGroups(_.fpWBPort, _.fpWBPriority)

  val nIntRd: Int = IssueParams.nIntRd
  val nFPRd: Int  = IssueParams.nFPRd
  val nIntWB: Int = IssueParams.nIntWB
  val nFPWB: Int  = IssueParams.nFPWB
}

/** Read-only DataPath performance counters for bring-up and tuning, excluded from functional handshakes. */
class DataPathPerf(val params: BundleParams = BundleParams()) extends Bundle {
  val intRdConflict        = Vec(IssueParams.nIntRd, UInt(32.W))
  val fpRdConflict         = Vec(IssueParams.nFPRd, UInt(32.W))
  val data0BlockForward    = UInt(32.W)
  val data0BlockLoad       = UInt(32.W)
  val data0BlockTotal      = UInt(32.W)
  val readPriorityAttempts = UInt(32.W)
  val regCacheMiss         = UInt(32.W)
  val data0BlockRead       = UInt(32.W)
  val data0BlockWB         = UInt(32.W)
  val intWBConflict        = Vec(IssueParams.nIntWB, UInt(32.W))
  val fpWBConflict         = Vec(IssueParams.nFPWB, UInt(32.W))
}

/** Responses and cancellations returned to Scheduler. Cache fills bypass this interface. */
class DataPathToIQIO(val params: BundleParams = BundleParams()) extends Bundle {
  val data0Resp   = Vec(IssueParams.nEXU, Valid(new IssueEntryResponse(params)))
  val data1Resp   = Vec(IssueParams.nEXU, Valid(new IssueEntryResponse(params)))
  val data0Cancel = Vec(IssueParams.nEXU, Bool())
}

class DataPathIO(val params: BundleParams = BundleParams(), predecoded: Boolean = false) extends Bundle {
  val ldCancel = Input(Vec(params.loadPipelineWidth, new LoadCancel))
  val flush    = Flipped(Valid(new RenameRedirect(params)))

  val hints  = Option.when(predecoded)(Input(Vec(IssueParams.nEXU, new IssueHints)))
  val fromIQ = MixedVec(
    IssueParams.allEXUs.map(e =>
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

  val intSelect    = Option.when(predecoded)(Input(Vec(IssueParams.nIntWB, RegFileSelection.integer)))
  val intWriteBack = Vec(IssueParams.nIntWB, Flipped(new RegisterWriteBundle(params.physicalRegWidth, params.xlen)))
  val fpWriteBack  = Vec(IssueParams.nFPWB, Flipped(new RegisterWriteBundle(params.physicalRegWidth, params.xlen)))

  val wbBusyTableWrite = Vec(IssueParams.nEXU, Input(new WBFUBusyTableWriteBundle(IssueParams.wbBusyTableWidth)))
  val wbBusyTableRead  = Vec(IssueParams.nEXU, Output(new WBFUBusyTableReadBundle(IssueParams.wbBusyTableWidth)))

  val pcRead    = Flipped(Vec(3, new PCTargetReadPort(params)))
  val bjuPCRead = Flipped(new BJUPCReadPort(params))

  val toIQ = new DataPathToIQIO(params)

  /** Destination metadata forwarded through Backend/CtrlBlock to Dispatch to filter same-cycle zero-latency wakeups. */
  val data0CancelToDispatch = Output(Vec(IssueParams.nEXU, new CancelSignal(params)))

  /** data1 output carries PRF data and control; BypassNetwork selects the data source. */
  val toBypassNetwork =
    Vec(IssueParams.nEXU, Decoupled(new EXUInput(params, ExecutionUnitParams(numRegSrc = params.numSrc))))

  /** RegCache read data, present only when enableRegCache is set. */
  val rcData =
    Option.when(params.enableRegCache)(Output(Vec(IssueParams.nEXU, Vec(params.numSrc, UInt(params.xlen.W)))))

  val rcFill  =
    Option.when(params.enableRegCache)(Output(Vec(IssueParams.nIntWB, Valid(new RegCacheFill(params)))))
  val rcAlloc =
    Option.when(params.enableRegCache)(Input(Vec(params.renameWidth, Valid(UInt(params.physicalRegWidth.W)))))

  val perf = Output(new DataPathPerf(params))
}
