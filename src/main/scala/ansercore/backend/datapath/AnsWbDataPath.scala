/* Global writeback path. Fixed-latency results, including FEX F2I, require a unique winner guaranteed by data0
 * checks/reservations and assert on conflicts. Fixed results use IntWB0/1/2; independent DIV/CSR/FENCE completion
 * uses IntWB3. Uncertain results remain in the EXU under fromExuReady backpressure; flushed results are discarded.
 * Selected integer/FP results feed PRF, Scheduler wakeups and Dispatch wbPregs; RegCache shares integer write
 * data. Each EXU and the shared uncertain-completion port have a ROB writeback record.
 */
package ansercore.backend.datapath

import ansercore.backend.exu.AnsExecResult
import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.{AnsExuParams, AnsIssueParams, AnsIssueUtils}
import ansercore.backend.rename.AnsRenameRedirect
import ansercore.backend.rob.{AnsBranchRedirect, AnsRobFlushInfo, AnsRobWbShape, AnsRobWbTopology, AnsRobWriteback}
import ansercore.mem.AnsLsuResult

class AnsWbDataPathIO(val params: BundleParams = BundleParams()) extends Bundle {
  require(params.loadPipelineWidth == AnsIssueParams.loadPipelineWidth, "LSU result lanes differ from load topology")

  val flush = Flipped(Valid(new AnsRenameRedirect(params)))

  val fromExu = MixedVec(AnsExecResult.ports.map(k => Flipped(Valid(new AnsExecResult(params, k)))))

  /** Result acceptance; uncertain results may hold, while rejection of a fixed result asserts. */
  val fromExuReady  = Vec(AnsIssueParams.nExu, Output(Bool()))
  val fromUncertain = Flipped(Decoupled(new AnsExecResult(params, "control")))

  /** Final LSU load results and independent store completions, excluding IQ-release feedback. */
  val fromLsu           = Vec(params.loadPipelineWidth, Flipped(Valid(new AnsLsuResult(params))))
  val fromLsuCompletion =
    Vec(AnsIssueParams.lsuCompletionWidth, Flipped(Valid(new AnsRobWriteback(params, AnsRobWbShape.store))))
  val branchAccepted    = Input(Bool())
  val redirect          = Output(Valid(new AnsBranchRedirect(params)))

  val toIntRf = Vec(AnsIssueParams.nIntWb, Output(new RegisterWriteBundle(params.physicalRegWidth, params.xlen)))
  val toFpRf  = Vec(AnsIssueParams.nFpWb, Output(new RegisterWriteBundle(params.physicalRegWidth, params.xlen)))

  /** Ports follow EXU indices: shared uncertain completion, load lanes, then STA/STD completions. */
  val toRob = Output(AnsRobWbTopology.backend.rawPorts(params))
}

class AnsWbDataPath(val params: BundleParams = BundleParams()) extends Module {
  val io = IO(new AnsWbDataPathIO(params))

  io.toRob    := 0.U.asTypeOf(io.toRob)
  io.redirect := 0.U.asTypeOf(io.redirect)

  private val wbTopology = AnsRobWbTopology.backend
  private val nExu       = AnsIssueParams.nExu
  private val nIntWb     = AnsIssueParams.nIntWb
  private val nFpWb      = AnsIssueParams.nFpWb

  private val flushed = VecInit((0 until nExu).map { e =>
    AnsIssueUtils.needFlush(io.fromExu(e).bits.robIdx, io.flush)
  })
  private val valid   = VecInit((0 until nExu).map(e => io.fromExu(e).valid && !flushed(e)))

  private val intEn = VecInit((0 until nExu).map { e =>
    val exu = AnsIssueParams.exuByIndex(e)
    valid(e) && !exu.isLoad.B && !exu.isStore.B && exu.writesInt.B && io
      .fromExu(e)
      .bits
      .intWen && !io.fromExu(e).bits.exceptionBits.orR && !io.fromExu(e).bits.replayInst
  })
  private val fpEn  = VecInit((0 until nExu).map { e =>
    val exu = AnsIssueParams.exuByIndex(e)
    valid(e) && !exu.isLoad.B && !exu.isStore.B && exu.writesFp.B && io
      .fromExu(e)
      .bits
      .fpWen && !io.fromExu(e).bits.exceptionBits.orR && !io.fromExu(e).bits.replayInst
  })
  private val held  = VecInit((0 until nExu).map { e =>
    val exu = AnsIssueParams.exuByIndex(e)
    (exu.hasUncertainFu && !exu.splitUncertain).B
  })

  private val intGrant = Wire(Vec(nExu, Bool()))
  private val fpGrant  = Wire(Vec(nExu, Bool()))
  intGrant.foreach(_ := true.B)
  fpGrant.foreach(_ := true.B)

  def connectFpWritePort(
    port:    Int,
    members: Seq[AnsExuParams],
  ): Unit = {
    val enabled  = VecInit(members.map(e => fpEn(e.exuIdx)))
    // A fixed result wins over a held result on the same port; the held result waits for arbitration.
    val fixedReq = VecInit(members.indices.map { i =>
      enabled(i) && !held(members(i).exuIdx)
    })
    val heldReq  = VecInit(members.indices.map { i =>
      enabled(i) && held(members(i).exuIdx)
    })
    val fixedOH  = PriorityEncoderOH(fixedReq.asUInt)
    val heldOH   = PriorityEncoderOH(heldReq.asUInt)
    val winnerOH = Mux(fixedReq.asUInt.orR, fixedOH, heldOH)
    val addr     = Mux1H(winnerOH, members.map(exu => io.fromExu(exu.exuIdx).bits.pdest))
    val data     = Mux1H(winnerOH, members.map(exu => io.fromExu(exu.exuIdx).bits.data(0)))
    val sink     = io.toFpRf(port)

    sink.wen  := enabled.asUInt.orR
    sink.addr := addr
    sink.data := data

    members.zipWithIndex.foreach { case (exu, i) =>
      fpGrant(exu.exuIdx) := !enabled(i) || winnerOH(i)
    }
  }

  def connectIntWritePort(port: Int, members: Seq[AnsExuParams]): Unit = {
    val requests = VecInit(members.map(e => intEn(e.exuIdx)))
    val winnerOH = PriorityEncoderOH(requests.asUInt)
    val addr     = Mux1H(winnerOH, members.map(e => io.fromExu(e.exuIdx).bits.pdest))
    val data     = Mux1H(winnerOH, members.map(e => io.fromExu(e.exuIdx).bits.data(0)))
    val sink     = io.toIntRf(port)

    sink.wen  := requests.asUInt.orR
    sink.addr := addr
    sink.data := data

    members.zipWithIndex.foreach { case (exu, i) =>
      intGrant(exu.exuIdx) := !requests(i) || winnerOH(i)
    }
  }

  // Ordinary EXUs use their assigned write ports; uncertain-completion and LSU ports connect below.
  for (p <- 0 until nIntWb) {
    AnsDataPathParams.intWbGroups.get(p) match {
      case Some(members) => connectIntWritePort(p, members)
      case None          =>
        io.toIntRf(p) := 0.U.asTypeOf(io.toIntRf(p))
    }
  }

  for (p <- 0 until nFpWb) {
    AnsDataPathParams.fpWbGroups.get(p) match {
      case Some(members) => connectFpWritePort(p, members)
      case None          => io.toFpRf(p) := 0.U.asTypeOf(io.toFpRf(p))
    }
  }

  /** Construct only the completion payload; each writeback path decides acceptance and flush handling. */
  def makeRobWriteback(out: ExuOutput): AnsRobWriteback = {
    val wb = WireInit(0.U.asTypeOf(new AnsRobWriteback(params)))
    wb.robIdx        := out.robIdx
    wb.robUopIdx     := out.robUopIdx
    wb.trapValue     := out.trapValue
    wb.exceptionBits := out.exceptionBits
    wb.replayInst    := out.replayInst
    // Existing scalar EXUs report terminal faults. Expanded producers must supply their own contract.
    wb.faultFinal    := out.exceptionBits.orR || out.replayInst
    wb.flushPipe     := out.commitSelfFlush
    wb.writeFflags   := out.writeFpFlags
    wb.fflags        := out.fpFlags
    wb
  }

  def makeRedirect(out: ExuOutput): AnsBranchRedirect = {
    val redirect = WireInit(0.U.asTypeOf(new AnsBranchRedirect(params)))
    redirect.robIdx            := out.robIdx
    redirect.ftqPtr            := out.ftqPtr
    redirect.ftqOffset         := out.ftqOffset
    redirect.target            := out.redirect.bits.target
    redirect.taken             := out.redirect.bits.taken
    redirect.targetAccessFault := out.redirect.bits.targetAccessFault
    redirect
  }

  // Acceptance semantics and ROB writeback.
  for (e <- 0 until nExu) {
    val out   = io.fromExu(e).bits.full
    // Only uncertain results need holding; FEX F2I writes back in a fixed slot.
    val intOk = !intEn(e) || intGrant(e)
    val fpOk  = !fpEn(e) || fpGrant(e)

    io.fromExuReady(e) := Mux(held(e), intOk && fpOk, true.B)

    // data0 reservations must guarantee a unique fixed-result winner to prevent permanent result loss.
    when(valid(e) && !held(e)) {
      when(intEn(e))(assert(intGrant(e), s"exu $e lost int write port $nIntWb"))
      when(fpEn(e))(assert(fpGrant(e), s"exu $e lost fp write port $nFpWb"))
    }

    val accepted = valid(e) && io.fromExuReady(e)
    if (!AnsIssueParams.exuByIndex(e).isLoad && !AnsIssueParams.exuByIndex(e).isStore) {
      val rob = io.toRob(wbTopology.index(AnsRobWbTopology.exu(e)))
      rob.valid := accepted && (if (AnsIssueParams.exuByIndex(e).hasRedirect)
                                  !out.redirect.valid || io.branchAccepted
                                else true.B)
      rob.bits.fromFull(makeRobWriteback(out))
    }
    if (AnsIssueParams.exuByIndex(e).hasRedirect) {
      io.redirect.valid := accepted && out.redirect.valid
      io.redirect.bits  := makeRedirect(out)
    }

  }
  // IntWB3 belongs exclusively to the merged uncertain completion channel. A
  // non-writing operation still handshakes and completes at ROB exactly once.
  io.fromUncertain.ready := true.B
  val u        = io.fromUncertain.bits.full
  val accepted = io.fromUncertain.fire && !AnsIssueUtils.needFlush(u.robIdx, io.flush)
  when(accepted) {
    assert(!u.fpWen, "uncertain scalar completion cannot write the FP register file")
  }
  val port     = io.toIntRf(AnsIssueParams.uncertainIntWbPort)
  port.wen  := accepted && u.intWen && !u.exceptionBits.orR && !u.replayInst
  port.addr := u.pdest
  port.data := u.data(0)
  val completion = io.toRob(wbTopology.index(AnsRobWbTopology.uncertain))
  completion.valid := accepted
  completion.bits.fromFull(makeRobWriteback(u))

  // Final load results write PRF/RegCache normally; faults or replayInst report only to ROB.
  for (lane <- io.fromLsu.indices) {
    val result   = io.fromLsu(lane)
    val accepted = result.valid && !AnsIssueUtils.needFlush(result.bits.robIdx, io.flush)
    val writes   = accepted && !result.bits.exceptionBits.orR && !result.bits.replayInst
    val intPort  = io.toIntRf(AnsIssueParams.lsuIntWbBase + lane)
    val fpPort   = io.toFpRf(AnsIssueParams.lsuFpWbBase + lane)
    intPort.wen  := writes && result.bits.intWen
    intPort.addr := result.bits.pdest
    intPort.data := result.bits.data
    fpPort.wen   := writes && result.bits.fpWen
    fpPort.addr  := result.bits.pdest
    fpPort.data  := result.bits.data
    val wb = io.toRob(wbTopology.index(AnsRobWbTopology.load(lane)))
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
  for (lane <- io.fromLsuCompletion.indices) {
    val event = io.fromLsuCompletion(lane)
    io.toRob(wbTopology.index(AnsRobWbTopology.store(lane))).bits.fromFull(event.bits)
    io.toRob(wbTopology.index(AnsRobWbTopology.store(lane))).valid :=
      event.valid && !AnsIssueUtils.needFlush(event.bits.robIdx, io.flush)
  }

}
