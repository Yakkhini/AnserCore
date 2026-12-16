/* Global writeback path. Fixed-latency results, including FEX F2I, require a unique winner guaranteed by data0
 * checks/reservations and assert on conflicts. Fixed results use IntWB0/1/2; independent DIV/CSR/FENCE completion
 * uses IntWB3. Uncertain results remain in the EXU under fromExuReady backpressure; flushed results are discarded.
 * Selected integer/FP results feed PRF, Scheduler wakeups and Dispatch wbPregs; RegCache shares integer write
 * data. Each EXU and the shared uncertain-completion port have a ROB writeback record.
 */
package ansercore.backend.datapath

import ansercore.backend.exu.ExecResult
import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.{ExuParams, IssueParams, IssueUtils}
import ansercore.backend.rename.RenameRedirect
import ansercore.backend.rob.{BranchRedirect, RobFlushInfo, RobWbShape, RobWbTopology, RobWriteback}
import ansercore.mem.AnsLsuResult

class WbDataPathIO(val params: BundleParams = BundleParams()) extends Bundle {
  require(params.loadPipelineWidth == IssueParams.loadPipelineWidth, "LSU result lanes differ from load topology")

  val flush = Flipped(Valid(new RenameRedirect(params)))

  val fromExu = MixedVec(ExecResult.ports.map(k => Flipped(Valid(new ExecResult(params, k)))))

  /** Result acceptance; uncertain results may hold, while rejection of a fixed result asserts. */
  val fromExuReady  = Vec(IssueParams.nExu, Output(Bool()))
  val fromUncertain = Flipped(Decoupled(new ExecResult(params, "control")))

  /** Final LSU load results and independent store completions, excluding IQ-release feedback. */
  val fromLsu           = Vec(params.loadPipelineWidth, Flipped(Valid(new AnsLsuResult(params))))
  val fromLsuCompletion =
    Vec(IssueParams.lsuCompletionWidth, Flipped(Valid(new RobWriteback(params, RobWbShape.store))))
  val branchAccepted    = Input(Bool())
  val redirect          = Output(Valid(new BranchRedirect(params)))

  val toIntRf = Vec(IssueParams.nIntWb, Output(new RegisterWriteBundle(params.physicalRegWidth, params.xlen)))
  val toFpRf  = Vec(IssueParams.nFpWb, Output(new RegisterWriteBundle(params.physicalRegWidth, params.xlen)))

  /** Ports follow EXU indices: shared uncertain completion, load lanes, then STA/STD completions. */
  val toRob = Output(RobWbTopology.backend.rawPorts(params))
}

class WbDataPath(val params: BundleParams = BundleParams()) extends Module {
  val io = IO(new WbDataPathIO(params))

  io.toRob    := 0.U.asTypeOf(io.toRob)
  io.redirect := 0.U.asTypeOf(io.redirect)

  private val wbTopology = RobWbTopology.backend
  private val nExu       = IssueParams.nExu
  private val nIntWb     = IssueParams.nIntWb
  private val nFpWb      = IssueParams.nFpWb

  private val flushed = VecInit((0 until nExu).map { e =>
    IssueUtils.needFlush(io.fromExu(e).bits.robIdx, io.flush)
  })
  private val valid   = VecInit((0 until nExu).map(e => io.fromExu(e).valid && !flushed(e)))

  private val intEn = VecInit((0 until nExu).map { e =>
    val exu = IssueParams.exuByIndex(e)
    valid(e) && !exu.isLoad.B && !exu.isStore.B && exu.writesInt.B && io
      .fromExu(e)
      .bits
      .intWen && !io.fromExu(e).bits.exceptionBits.orR && !io.fromExu(e).bits.replayInst
  })
  private val fpEn  = VecInit((0 until nExu).map { e =>
    val exu = IssueParams.exuByIndex(e)
    valid(e) && !exu.isLoad.B && !exu.isStore.B && exu.writesFp.B && io
      .fromExu(e)
      .bits
      .fpWen && !io.fromExu(e).bits.exceptionBits.orR && !io.fromExu(e).bits.replayInst
  })
  private val held  = VecInit((0 until nExu).map { e =>
    val exu = IssueParams.exuByIndex(e)
    (exu.hasUncertainFu && !exu.splitUncertain).B
  })

  private val intGrant = Wire(Vec(nExu, Bool()))
  private val fpGrant  = Wire(Vec(nExu, Bool()))
  intGrant.foreach(_ := true.B)
  fpGrant.foreach(_ := true.B)

  def connectFpWritePort(
    port:    Int,
    members: Seq[ExuParams],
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

  def connectIntWritePort(port: Int, members: Seq[ExuParams]): Unit = {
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
    DataPathParams.intWbGroups.get(p) match {
      case Some(members) => connectIntWritePort(p, members)
      case None          =>
        io.toIntRf(p) := 0.U.asTypeOf(io.toIntRf(p))
    }
  }

  for (p <- 0 until nFpWb) {
    DataPathParams.fpWbGroups.get(p) match {
      case Some(members) => connectFpWritePort(p, members)
      case None          => io.toFpRf(p) := 0.U.asTypeOf(io.toFpRf(p))
    }
  }

  /** Construct only the completion payload; each writeback path decides acceptance and flush handling. */
  def makeRobWriteback(out: ExuOutput): RobWriteback = {
    val wb = WireInit(0.U.asTypeOf(new RobWriteback(params)))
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

  def makeRedirect(out: ExuOutput): BranchRedirect = {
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
    if (!IssueParams.exuByIndex(e).isLoad && !IssueParams.exuByIndex(e).isStore) {
      val rob = io.toRob(wbTopology.index(RobWbTopology.exu(e)))
      rob.valid := accepted && (if (IssueParams.exuByIndex(e).hasRedirect)
                                  !out.redirect.valid || io.branchAccepted
                                else true.B)
      rob.bits.fromFull(makeRobWriteback(out))
    }
    if (IssueParams.exuByIndex(e).hasRedirect) {
      io.redirect.valid := accepted && out.redirect.valid
      io.redirect.bits  := makeRedirect(out)
    }

  }
  // IntWB3 belongs exclusively to the merged uncertain completion channel. A
  // non-writing operation still handshakes and completes at ROB exactly once.
  io.fromUncertain.ready := true.B
  val u        = io.fromUncertain.bits.full
  val accepted = io.fromUncertain.fire && !IssueUtils.needFlush(u.robIdx, io.flush)
  when(accepted) {
    assert(!u.fpWen, "uncertain scalar completion cannot write the FP register file")
  }
  val port     = io.toIntRf(IssueParams.uncertainIntWbPort)
  port.wen  := accepted && u.intWen && !u.exceptionBits.orR && !u.replayInst
  port.addr := u.pdest
  port.data := u.data(0)
  val completion = io.toRob(wbTopology.index(RobWbTopology.uncertain))
  completion.valid := accepted
  completion.bits.fromFull(makeRobWriteback(u))

  // Final load results write PRF/RegCache normally; faults or replayInst report only to ROB.
  for (lane <- io.fromLsu.indices) {
    val result   = io.fromLsu(lane)
    val accepted = result.valid && !IssueUtils.needFlush(result.bits.robIdx, io.flush)
    val writes   = accepted && !result.bits.exceptionBits.orR && !result.bits.replayInst
    val intPort  = io.toIntRf(IssueParams.lsuIntWbBase + lane)
    val fpPort   = io.toFpRf(IssueParams.lsuFpWbBase + lane)
    intPort.wen  := writes && result.bits.intWen
    intPort.addr := result.bits.pdest
    intPort.data := result.bits.data
    fpPort.wen   := writes && result.bits.fpWen
    fpPort.addr  := result.bits.pdest
    fpPort.data  := result.bits.data
    val wb = io.toRob(wbTopology.index(RobWbTopology.load(lane)))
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
    io.toRob(wbTopology.index(RobWbTopology.store(lane))).bits.fromFull(event.bits)
    io.toRob(wbTopology.index(RobWbTopology.store(lane))).valid :=
      event.valid && !IssueUtils.needFlush(event.bits.robIdx, io.flush)
  }

}
