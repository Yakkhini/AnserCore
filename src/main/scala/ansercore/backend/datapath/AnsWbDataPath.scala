/* 全局写回通路。
 *
 * ExeUnit 的结果在这里按物理写回口仲裁：
 *   - 固定延迟结果（含 FEX 的 F2I 整数结果）必须由 data0 预约/检查保证唯一 winner，冲突时 assert；
 *   - 固定结果使用 IntWB0/1/2；独立 DIV/CSR/FENCE 完成接口使用 IntWB3；
 *   - 不确定结果通过 fromExuReady 反压，在 EXU 内保持；
 *   - 被 flush 的结果直接丢弃；
 *   - 仲裁后的 int/fp 写口同时作为 PRF 写数据、Scheduler 的 WB 唤醒源和
 *     Dispatch 的 wbPregs 来源；RegCache 复用 int 写口的数据；
 *   - 每个 EXU 和单不定长完成口各有一份 ROB 写回记录。
 */
package ansercore.backend.datapath

import ansercore.backend.exu.AnsExecResult
import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.{AnsExuParams, AnsIssueParams, AnsIssueUtils}
import ansercore.backend.rename.AnsRenameRedirect
import ansercore.backend.rob.{AnsBranchRedirect, AnsRobFlushInfo, AnsRobWbShape, AnsRobWriteback}
import ansercore.mem.AnsLsuResult

class AnsWbDataPathIO(val params: BundleParams = BundleParams()) extends Bundle {
  require(params.loadPipelineWidth == AnsIssueParams.loadPipelineWidth, "LSU result lanes differ from load topology")

  val flush = Flipped(Valid(new AnsRenameRedirect(params)))

  val fromExu = MixedVec(AnsExecResult.ports.map(k => Flipped(Valid(new AnsExecResult(params, k)))))

  /** 结果是否被接收；只有不确定结果允许保持，固定结果拒绝触发断言。 */
  val fromExuReady  = Vec(AnsIssueParams.nExu, Output(Bool()))
  val fromUncertain = Flipped(Decoupled(new AnsExecResult(params, "control")))

  /** LSU load 最终结果与独立 Store 完成事件；不接收 IQ 释放反馈。 */
  val fromLsu           = Vec(params.loadPipelineWidth, Flipped(Valid(new AnsLsuResult(params))))
  val fromLsuCompletion =
    Vec(AnsIssueParams.lsuCompletionWidth, Flipped(Valid(new AnsRobWriteback(params, AnsRobWbShape.store))))
  val redirects         = Vec(1, Output(Valid(new AnsBranchRedirect(params))))

  val toIntRf = Vec(AnsIssueParams.nIntWb, Output(new RegisterWriteBundle(params.physicalRegWidth, params.xlen)))
  val toFpRf  = Vec(AnsIssueParams.nFpWb, Output(new RegisterWriteBundle(params.physicalRegWidth, params.xlen)))

  /** RegCache 写口：与 int PRF 写口同源，由 DataPath 内部接到 RegCache。 */
  val rcWrite = Vec(AnsIssueParams.nIntWb, Output(new RegisterWriteBundle(params.physicalRegWidth, params.xlen)))

  /** EXU 索引后依次为不定长完成口、各 load lane 的结果口、各 STA / STD 的完成事件口。 */
  val toRob = MixedVec(AnsRobWbShape.backend.map(s => Output(Valid(new AnsRobWriteback(params, s)))))
}

class AnsWbDataPath(val params: BundleParams = BundleParams()) extends Module {
  val io = IO(new AnsWbDataPathIO(params))

  io.toRob     := 0.U.asTypeOf(io.toRob)
  io.redirects := 0.U.asTypeOf(io.redirects)

  private val nExu   = AnsIssueParams.nExu
  private val nIntWb = AnsIssueParams.nIntWb
  private val nFpWb  = AnsIssueParams.nFpWb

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
    // 同口若同时有固定结果与保持结果，固定结果优先，保持结果等待下一次仲裁。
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

    sink.wen         := requests.asUInt.orR
    sink.addr        := addr
    sink.data        := data
    io.rcWrite(port) := sink

    members.zipWithIndex.foreach { case (exu, i) =>
      intGrant(exu.exuIdx) := !requests(i) || winnerOH(i)
    }
  }

  // 普通 EXU 只参与所属写口的仲裁；独立不定长和 LSU 写口在下方连接。
  for (p <- 0 until nIntWb) {
    AnsDataPathParams.intWbGroups.get(p) match {
      case Some(members) => connectIntWritePort(p, members)
      case None          =>
        io.toIntRf(p) := 0.U.asTypeOf(io.toIntRf(p))
        io.rcWrite(p) := 0.U.asTypeOf(io.rcWrite(p))
    }
  }

  for (p <- 0 until nFpWb) {
    AnsDataPathParams.fpWbGroups.get(p) match {
      case Some(members) => connectFpWritePort(p, members)
      case None          => io.toFpRf(p) := 0.U.asTypeOf(io.toFpRf(p))
    }
  }

  /** 只构造完成载荷；是否接收、是否被 flush 仍由各写回路径决定。 */
  def makeRobWriteback(out: ExuOutput): AnsRobWriteback = {
    val wb = WireInit(0.U.asTypeOf(new AnsRobWriteback(params)))
    wb.robIdx        := out.robIdx
    wb.robUopIdx     := out.robUopIdx
    wb.trapValue     := out.trapValue
    wb.nextValid.get := out.flushTarget.valid || out.resolvedNextPc.valid
    when(out.flushTarget.valid || out.resolvedNextPc.valid) {
      assert(!out.exceptionBits.orR, "fault cannot also resolve a successor")
      wb.value.get := Mux(out.flushTarget.valid, out.flushTarget.bits, out.resolvedNextPc.bits)
    }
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
    redirect.robIdx    := out.robIdx
    redirect.ftqPtr    := out.ftqPtr
    redirect.ftqOffset := out.ftqOffset
    redirect.target    := out.redirect.bits.target
    redirect
  }

  // ---- 接受语义与 ROB 写回 ----
  for (e <- 0 until nExu) {
    val out   = io.fromExu(e).bits.full
    // 只有不确定结果需要保持；FEX 的 F2I 整数结果按固定槽写回。
    val intOk = !intEn(e) || intGrant(e)
    val fpOk  = !fpEn(e) || fpGrant(e)

    io.fromExuReady(e) := Mux(held(e), intOk && fpOk, true.B)

    // 固定结果必须由 data0 预约保证唯一 winner；否则结果会永久丢失。
    when(valid(e) && !held(e)) {
      when(intEn(e))(assert(intGrant(e), s"exu $e lost int write port $nIntWb"))
      when(fpEn(e))(assert(fpGrant(e), s"exu $e lost fp write port $nFpWb"))
    }

    val accepted = valid(e) && io.fromExuReady(e)
    if (!AnsIssueParams.exuByIndex(e).isLoad && !AnsIssueParams.exuByIndex(e).isStore) {
      val rob = io.toRob(e)
      rob.valid := accepted
      rob.bits.fromFull(makeRobWriteback(out))
    }
    if (e == 5) {
      io.redirects(0).valid := accepted && out.redirect.valid
      io.redirects(0).bits  := makeRedirect(out)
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
  port.wen                                      := accepted && u.intWen && !u.exceptionBits.orR && !u.replayInst
  port.addr                                     := u.pdest
  port.data                                     := u.data(0)
  io.rcWrite(AnsIssueParams.uncertainIntWbPort) := port
  val completion = io.toRob(AnsIssueParams.uncertainCompletionIdx)
  completion.valid := accepted
  completion.bits.fromFull(makeRobWriteback(u))

  // Load 最终结果：正常结果写 PRF / RegCache；异常或 replayInst 只上报 ROB。
  for (lane <- io.fromLsu.indices) {
    val result   = io.fromLsu(lane)
    val accepted = result.valid && !AnsIssueUtils.needFlush(result.bits.robIdx, io.flush)
    val writes   = accepted && !result.bits.exceptionBits.orR && !result.bits.replayInst
    val intPort  = io.toIntRf(AnsIssueParams.lsuIntWbBase + lane)
    val fpPort   = io.toFpRf(AnsIssueParams.lsuFpWbBase + lane)
    intPort.wen                                    := writes && result.bits.intWen
    intPort.addr                                   := result.bits.pdest
    intPort.data                                   := result.bits.data
    fpPort.wen                                     := writes && result.bits.fpWen
    fpPort.addr                                    := result.bits.pdest
    fpPort.data                                    := result.bits.data
    io.rcWrite(AnsIssueParams.lsuIntWbBase + lane) := intPort
    val wb = io.toRob(AnsIssueParams.lsuResultCompletionBase + lane)
    wb.valid              := accepted
    wb.bits.robIdx        := result.bits.robIdx
    wb.bits.robUopIdx     := result.bits.robUopIdx
    wb.bits.exceptionBits := result.bits.exceptionBits
    wb.bits.trapValue     := result.bits.trapValue
    wb.bits.replayInst    := result.bits.replayInst
    wb.bits.mmio          := result.bits.mmio
    when(accepted)(assert(!(result.bits.intWen && result.bits.fpWen), "LSU result writes two register files"))
  }

  // Store 地址 / 数据完成事件独立上报 ROB，不占 PRF 写口，也不与 load lane 配对。
  for (lane <- io.fromLsuCompletion.indices) {
    val event = io.fromLsuCompletion(lane)
    io.toRob(AnsIssueParams.lsuEventCompletionBase + lane).bits.fromFull(event.bits)
    io.toRob(AnsIssueParams.lsuEventCompletionBase + lane).valid :=
      event.valid && !AnsIssueUtils.needFlush(event.bits.robIdx, io.flush)
  }

}
