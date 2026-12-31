// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Global writeback path. Fixed-latency results, including FEX F2I, require a unique winner guaranteed by data0
 * checks/reservations and assert on conflicts. Fixed results use IntWB0/1/2; independent DIV/CSR/FENCE completion
 * uses IntWB3. Uncertain results remain in the EXU under fromEXUReady backpressure; flushed results are discarded.
 * Selected integer/FP results feed PRF, Scheduler wakeups and Dispatch wbPregs; RegCache shares integer write
 * data. Each EXU and the shared uncertain-completion port have a ROB writeback record.
 */
package ansercore.backend.datapath

import ansercore.backend.exu.ExecResult
import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.{EXUParams, IssueParams, IssueUtils}
import ansercore.backend.rename.RenameRedirect
import ansercore.backend.rob.{BranchRedirect, ROBFlushInfo, ROBWBShape, ROBWBTopology, ROBWriteback}
import ansercore.mem.LsuResult

class WBDataPathIO(val params: BundleParams = BundleParams()) extends Bundle {
  require(params.loadPipelineWidth == IssueParams.loadPipelineWidth, "LSU result lanes differ from load topology")

  val flush = Flipped(Valid(new RenameRedirect(params)))

  val fromEXU = MixedVec(ExecResult.ports.map(k => Flipped(Valid(new ExecResult(params, k)))))

  /** Result acceptance; uncertain results may hold, while rejection of a fixed result asserts. */
  val fromEXUReady  = Vec(IssueParams.nEXU, Output(Bool()))
  val fromUncertain = Flipped(Decoupled(new ExecResult(params, "control")))

  /** Final LSU load results and independent store completions, excluding IQ-release feedback. */
  val fromLSU           = Vec(params.loadPipelineWidth, Flipped(Valid(new LsuResult(params))))
  val fromLSUCompletion =
    Vec(IssueParams.lsuCompletionWidth, Flipped(Valid(new ROBWriteback(params, ROBWBShape.Store))))
  val branchAccepted    = Input(Bool())
  val redirect          = Output(Valid(new BranchRedirect(params)))
  val fetchFault        = Output(Valid(new FetchFaultTarget(params)))

  val intSelect = Output(Vec(IssueParams.nIntWB, RegFileSelection.integer))
  val toIntRF   = Vec(IssueParams.nIntWB, Output(new RegisterWriteBundle(params.physicalRegWidth, params.xlen)))
  val toFPRF    = Vec(IssueParams.nFPWB, Output(new RegisterWriteBundle(params.physicalRegWidth, params.xlen)))

  /** Ports follow EXU indices: shared uncertain completion, load lanes, then STA/STD completions. */
  val toROB = Output(ROBWBTopology.backend.rawPorts(params))
}

class WBDataPath(val params: BundleParams = BundleParams()) extends Module {
  val io = IO(new WBDataPathIO(params))

  io.toROB      := 0.U.asTypeOf(io.toROB)
  io.redirect   := 0.U.asTypeOf(io.redirect)
  io.fetchFault := 0.U.asTypeOf(io.fetchFault)

  private val wbTopology = ROBWBTopology.backend
  private val nEXU       = IssueParams.nEXU
  private val nIntWB     = IssueParams.nIntWB
  private val nFPWB      = IssueParams.nFPWB

  private val flushed = VecInit((0 until nEXU).map { e =>
    IssueUtils.flushByIndex(io.fromEXU(e).bits.robIdx, io.flush)
  })
  private val valid   = VecInit((0 until nEXU).map(e => io.fromEXU(e).valid && !flushed(e)))

  private val intEn = VecInit((0 until nEXU).map { e =>
    val exu = IssueParams.exuByIndex(e)
    valid(e) && !exu.isLoad.B && !exu.isStore.B && exu.writesInt.B && io
      .fromEXU(e)
      .bits
      .intWen && !io.fromEXU(e).bits.exceptionBits.orR && !io.fromEXU(e).bits.replayInst
  })
  private val fpEn  = VecInit((0 until nEXU).map { e =>
    val exu = IssueParams.exuByIndex(e)
    valid(e) && !exu.isLoad.B && !exu.isStore.B && exu.writesFP.B && io
      .fromEXU(e)
      .bits
      .fpWen && !io.fromEXU(e).bits.exceptionBits.orR && !io.fromEXU(e).bits.replayInst
  })
  private val held  = VecInit((0 until nEXU).map { e =>
    val exu = IssueParams.exuByIndex(e)
    (exu.hasUncertainFU && !exu.splitUncertain).B
  })

  private val intGrant = Wire(Vec(nEXU, Bool()))
  private val fpGrant  = Wire(Vec(nEXU, Bool()))
  intGrant.foreach(_ := true.B)
  fpGrant.foreach(_ := true.B)

  def connectFPWritePort(
    port:    Int,
    members: Seq[EXUParams],
  ): Unit = {
    val enabled       = VecInit(members.map(e => fpEn(e.exuIdx)))
    // A fixed result wins over a held result on the same port; the held result waits for arbitration.
    val (late, fixed) = members.indices.partition(i => members(i).hasUncertainFU && !members(i).splitUncertain)
    val priority      = fixed ++ late
    val winnerOH      = VecInit(members.indices.map { i =>
      val earlier = priority.takeWhile(_ != i)
      enabled(i) && !earlier.map(enabled(_)).foldLeft(false.B)(_ || _)
    }).asUInt
    // The address is consumed only with wen. Use the last candidate
    // as the default instead of waiting for its own enable.
    val addr          = PriorityMux(winnerOH.asBools, members.map(exu => io.fromEXU(exu.exuIdx).bits.pdest))
    val data          = Mux1H(winnerOH, members.map(exu => io.fromEXU(exu.exuIdx).bits.data(0)))
    val sink          = io.toFPRF(port)

    sink.wen  := enabled.asUInt.orR
    sink.addr := addr
    sink.data := data

    members.zipWithIndex.foreach { case (exu, i) =>
      fpGrant(exu.exuIdx) := !enabled(i) || winnerOH(i)
    }
  }

  import RegFileSelection.intAddress
  for (port <- 0 until nIntWB) {
    io.intSelect(port) := intAddress(io.toIntRF(port).addr)
  }

  def connectIntWritePort(port: Int, members: Seq[EXUParams]): Unit = {
    val requests = VecInit(members.map(e => intEn(e.exuIdx)))
    val winnerOH = PriorityEncoderOH(requests.asUInt)
    val addr     = PriorityMux(requests, members.map(e => io.fromEXU(e.exuIdx).bits.pdest))
    val data     = Mux1H(winnerOH, members.map(e => io.fromEXU(e.exuIdx).bits.data(0)))
    val sink     = io.toIntRF(port)
    if (members.size > 1) {
      io.intSelect(port) := Mux1H(winnerOH, members.map(e => intAddress(io.fromEXU(e.exuIdx).bits.pdest)))
    }

    sink.wen  := requests.asUInt.orR
    sink.addr := addr
    sink.data := data

    members.zipWithIndex.foreach { case (exu, i) =>
      intGrant(exu.exuIdx) := !requests(i) || winnerOH(i)
    }
  }

  // Ordinary EXUs use their assigned write ports; uncertain-completion and LSU ports connect below.
  for (p <- 0 until nIntWB) {
    DataPathParams.intWBGroups.get(p) match {
      case Some(members) => connectIntWritePort(p, members)
      case None          =>
        io.toIntRF(p) := 0.U.asTypeOf(io.toIntRF(p))
    }
  }

  for (p <- 0 until nFPWB) {
    DataPathParams.fpWBGroups.get(p) match {
      case Some(members) => connectFPWritePort(p, members)
      case None          => io.toFPRF(p) := 0.U.asTypeOf(io.toFPRF(p))
    }
  }

  /** Construct only the completion payload; each writeback path decides acceptance and flush handling. */
  def makeROBWriteback(out: EXUOutput): ROBWriteback = {
    val wb = WireInit(0.U.asTypeOf(new ROBWriteback(params)))
    wb.robIdx        := out.robIdx
    wb.robUopIdx     := out.robUopIdx
    wb.trapValue     := out.trapValue
    wb.exceptionBits := out.exceptionBits
    wb.replayInst    := out.replayInst
    // Existing scalar EXUs report terminal faults. Expanded producers must supply their own contract.
    wb.faultFinal    := out.exceptionBits.orR || out.replayInst
    wb.flushPipe     := out.commitSelfFlush || out.redirect.bits.targetAccessFault || out.redirect.bits.targetPageFault
    wb.writeFflags   := out.writeFPFlags
    wb.fflags        := out.fpFlags
    wb
  }

  def makeRedirect(out: EXUOutput): BranchRedirect = {
    val redirect = WireInit(0.U.asTypeOf(new BranchRedirect(params)))
    redirect.robIdx            := out.robIdx
    redirect.ftqPtr            := out.ftqPtr
    redirect.ftqOffset         := out.ftqOffset
    redirect.target            := out.redirect.bits.target
    redirect.taken             := out.redirect.bits.taken
    redirect.targetAccessFault := out.redirect.bits.targetAccessFault
    redirect
  }

  // Acceptance semantics and ROB writeback.
  for (e <- 0 until nEXU) {
    val out   = io.fromEXU(e).bits.full
    // Only uncertain results need holding; FEX F2I writes back in a fixed slot.
    val intOk = !intEn(e) || intGrant(e)
    val fpOk  = !fpEn(e) || fpGrant(e)

    io.fromEXUReady(e) := Mux(held(e), intOk && fpOk, true.B)

    // data0 reservations must guarantee a unique fixed-result winner to prevent permanent result loss.
    when(valid(e) && !held(e)) {
      when(intEn(e))(assert(intGrant(e), s"exu $e lost int write port $nIntWB"))
      when(fpEn(e))(assert(fpGrant(e), s"exu $e lost fp write port $nFPWB"))
    }

    val accepted    = valid(e) && io.fromEXUReady(e)
    val targetFault = out.redirect.bits.targetAccessFault || out.redirect.bits.targetPageFault
    if (!IssueParams.exuByIndex(e).isLoad && !IssueParams.exuByIndex(e).isStore) {
      val rob = io.toROB(wbTopology.index(ROBWBTopology.exu(e)))
      rob.valid := accepted && (if (IssueParams.exuByIndex(e).hasRedirect)
                                  !out.redirect.valid || targetFault || io.branchAccepted
                                else true.B)
      rob.bits.fromFull(makeROBWriteback(out))
    }
    if (IssueParams.exuByIndex(e).hasRedirect) {
      io.redirect.valid         := accepted && out.redirect.valid && !targetFault
      io.redirect.bits          := makeRedirect(out)
      io.fetchFault.valid       := accepted && targetFault
      io.fetchFault.bits.robIdx := out.robIdx
      io.fetchFault.bits.target := out.resolvedNextPC.bits
      io.fetchFault.bits.cause  := Mux(out.redirect.bits.targetPageFault, 12.U, 1.U)
    }

  }
  // IntWB3 belongs exclusively to the merged uncertain completion channel. A
  // non-writing operation still handshakes and completes at ROB exactly once.
  io.fromUncertain.ready := true.B
  val u        = io.fromUncertain.bits.full
  val accepted = io.fromUncertain.fire && !IssueUtils.flushByIndex(u.robIdx, io.flush)
  when(accepted) {
    assert(!u.fpWen, "uncertain scalar completion cannot write the FP register file")
  }
  val port     = io.toIntRF(IssueParams.uncertainIntWBPort)
  port.wen  := accepted && u.intWen && !u.exceptionBits.orR && !u.replayInst
  port.addr := u.pdest
  port.data := u.data(0)
  val completion = io.toROB(wbTopology.index(ROBWBTopology.Uncertain))
  completion.valid := accepted
  completion.bits.fromFull(makeROBWriteback(u))

  // Final load results write PRF/RegCache normally; faults or replayInst report only to ROB.
  for (lane <- io.fromLSU.indices) {
    val result   = io.fromLSU(lane)
    val accepted = result.valid && !IssueUtils.flushByIndex(result.bits.robIdx, io.flush)
    val writes   = accepted && !result.bits.exceptionBits.orR && !result.bits.replayInst
    val intPort  = io.toIntRF(IssueParams.lsuIntWBBase + lane)
    val fpPort   = io.toFPRF(IssueParams.lsuFPWBBase + lane)
    intPort.wen  := writes && result.bits.intWen
    intPort.addr := result.bits.pdest
    intPort.data := result.bits.data
    fpPort.wen   := writes && result.bits.fpWen
    fpPort.addr  := result.bits.pdest
    fpPort.data  := result.bits.data
    val wb = io.toROB(wbTopology.index(ROBWBTopology.load(lane)))
    wb.valid              := accepted
    wb.bits.robIdx        := result.bits.robIdx
    wb.bits.robUopIdx     := result.bits.robUopIdx
    wb.bits.exceptionBits := result.bits.exceptionBits
    wb.bits.trapValue     := result.bits.trapValue
    wb.bits.replayInst    := result.bits.replayInst
    wb.bits.mmio          := result.bits.mmio
    when(accepted)(assert(!(result.bits.intWen && result.bits.fpWen), "LSU result writes two register files"))
  }

  // Store address/data completions report independently to ROB, use no PRF port and are not paired with load lanes.
  for (lane <- io.fromLSUCompletion.indices) {
    val event = io.fromLSUCompletion(lane)
    io.toROB(wbTopology.index(ROBWBTopology.store(lane))).bits.fromFull(event.bits)
    io.toROB(wbTopology.index(ROBWBTopology.store(lane))).valid :=
      event.valid && !IssueUtils.flushByIndex(event.bits.robIdx, io.flush)
  }

}
