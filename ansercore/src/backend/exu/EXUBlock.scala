// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu

import chisel3._
import chisel3.util._

import ansercore.backend.Address
import ansercore.backend.Bundles._
import ansercore.backend.issue.{IssueParams, IssueUtils}
import ansercore.backend.rename.RenameRedirect

class EXUDelayPipe(val depth: Int, gen: ExecRequest, val params: BundleParams = BundleParams()) extends Module {
  require(depth >= 0)
  val io = IO(new Bundle {
    val flush = Input(Valid(new RenameRedirect(params)))
    val enq   = Input(Valid(gen.cloneType))
    val out   = Output(Valid(gen.cloneType))
  })

  if (depth == 0) {
    io.out := io.enq
  } else {
    val valids = io.enq.valid +: Seq.fill(depth)(RegInit(false.B))
    val bits   = io.enq.bits +: Seq.fill(depth)(Reg(gen.cloneType))

    for (i <- 0 until depth) {
      val flushed = IssueUtils.needFlush(bits(i).robIdx, io.flush)
      valids(i + 1) := valids(i) && !flushed
      when(valids(i)) {
        bits(i + 1) := bits(i)
      }
    }

    io.out.valid := valids.last && !IssueUtils.needFlush(bits.last.robIdx, io.flush)
    io.out.bits  := bits.last
  }
}

class EXUBlockStubIO(val params: BundleParams = BundleParams()) extends Bundle {
  val fetchMode = Input(UInt(4.W))
  val flush     = Input(Valid(new RenameRedirect(params)))
  val in        =
    MixedVec(ExecKind.ports.map(k => Flipped(Decoupled(new ExecRequest(params, k)))))
  val out       = MixedVec(ExecResult.ports.map(k => Valid(new ExecResult(params, k))))

  /** WBDataPath acceptance; uncertain results hold while outReady is low. */
  val outReady = Vec(IssueParams.nEXU, Input(Bool()))

  val control       = Decoupled(new ExecRequest(params, ExecKind.Control))
  val controlResult = Flipped(Decoupled(new ExecResult(params, "control")))

  val uncertainBusy = Vec(IssueParams.nEXU, Output(UInt(FUType.Width.W)))
  val uncertainIn   = MixedVec(
    Seq(ExecKind.DIV, ExecKind.Control).map(k => Flipped(Decoupled(new ExecRequest(params, k))))
  )
  val uncertainOut  = Decoupled(new ExecResult(params, "control"))

}

/** Shared EXU flow control. Only the combinational evaluator changes between simulation models. */
class EXUBlock(
  val params:          BundleParams = BundleParams(),
  val model:           EXUModel     = EXUModel.Stub,
  val externalControl: Boolean      = true,
) extends Module {
  require(model == EXUModel.Stub || externalControl, "DPI requires the external CSR and maintenance ports")
  val io = IO(new EXUBlockStubIO(params))

  private def evaluate(req: ExecRequest, valid: Bool): EXUOutput = {
    val uop   = req.full
    val value = model match {
      case EXUModel.Stub   => EXUBlockStub.compute(uop)
      case _: EXUModel.DPI => EXUDPI.compute(req, uop, valid && !reset.asBool)
    }
    val out   = WireInit(0.U.asTypeOf(new EXUOutput(params, ExecutionUnitParams())))
    out.data(0)         := value.data
    out.writeFPFlags    := value.flags.orR
    out.fpFlags         := value.flags
    out.pdest           := uop.pdest
    out.robIdx          := uop.robIdx
    out.robUopIdx       := uop.robUopIdx
    out.ftqOffset       := uop.ftqOffset
    out.fuType          := uop.fuType
    out.intWen          := uop.intWen
    out.fpWen           := uop.fpWen
    out.ftqPtr          := uop.ftqPtr
    out.commitSelfFlush := uop.commitSelfFlush
    out.lqIdx           := uop.lqIdx
    out.sqIdx           := uop.sqIdx
    if (req.kind == ExecKind.BJU) {
      val actual = Mux(value.taken, value.target, uop.pc + uop.nextPCOffset)
      val fault  = Address.fetchFault(actual, io.fetchMode)
      out.resolvedNextPC.valid            := true.B
      out.resolvedNextPC.bits             := actual
      out.redirect.valid                  := !uop.predictValid || value.taken =/= uop.predictTaken ||
        actual =/= uop.predictTarget || fault.orR
      out.redirect.bits.taken             := value.taken
      out.redirect.bits.targetAccessFault := fault === 1.U
      out.redirect.bits.targetPageFault   := fault === 12.U
      out.redirect.bits.target            := actual
    }
    out
  }

  // Capture once, then retain the result through execution and writeback stalls.
  private def heldResult(in: DecoupledIO[ExecRequest], out: DecoupledIO[ExecResult]): Bool = {
    val valid   = RegInit(false.B)
    val result  = Reg(chiselTypeOf(out.bits))
    val flushed = IssueUtils.needFlush(result.robIdx, io.flush)
    val accept  = in.fire && !IssueUtils.needFlush(in.bits.robIdx, io.flush)
    val next    = evaluate(in.bits, accept)
    val cycles  = model.cycles(in.bits.kind)
    val done    =
      if (cycles == 1) true.B
      else {
        val remaining = RegInit(0.U(log2Ceil(cycles).W))
        when(accept) {
          remaining := (cycles - 1).U
        }.elsewhen(flushed) {
          remaining := 0.U
        }.elsewhen(valid && remaining.orR) {
          remaining := remaining - 1.U
        }
        !remaining.orR
      }
    in.ready := !valid || flushed
    out.valid := valid && !flushed && done
    out.bits  := result
    when(accept) {
      valid := true.B
      result.fromFull(next)
    }.elsewhen(flushed || out.fire) {
      valid := false.B
    }
    valid && !flushed
  }

  val arb = Module(new UncertainCompletionArbiter(params))
  arb.io.flush           := io.flush
  io.uncertainOut        <> arb.io.out
  io.control.valid       := false.B
  io.control.bits        := 0.U.asTypeOf(io.control.bits)
  io.controlResult.ready := false.B
  val splitBusy = io.uncertainIn.zipWithIndex
    .map { case (in, i) =>
      val busy = if (externalControl && i == 1) {
        val occupied = RegInit(false.B)
        val owner    = Reg(UInt(params.robIndexWidth.W))
        io.control.valid := in.valid && !occupied
        io.control.bits  := in.bits
        in.ready         := io.control.ready && !occupied
        arb.io.in(i)     <> io.controlResult
        when(in.fire) {
          occupied := true.B
          owner    := in.bits.robIdx
        }
        when(io.controlResult.fire)(occupied := false.B)
        when(occupied && IssueUtils.needFlush(owner, io.flush)) {
          assert(false.B, "non-speculative control operation cannot be flushed before completion")
        }
        occupied
      } else heldResult(in, arb.io.in(i))
      Mux(busy, IssueParams.uncertainOwner.uncertainGroups(i).reduce(_ | _).U(FUType.Width.W), 0.U(FUType.Width.W))
    }
    .reduce(_ | _)

  for (e <- 0 until IssueParams.nEXU) {
    val exu = IssueParams.exuByIndex(e)
    val in  = io.in(e)
    val out = io.out(e)
    io.uncertainBusy(e) := 0.U
    if (exu.hasCertainFU) {
      // One pipe per distinct scheduled latency. Evaluate only the live winner at its reserved cycle.
      val fu    = in.bits.full.fuType
      val pipes = exu.fuLatencyMap.toSeq.groupBy(_._2).toSeq.sortBy(_._1).map { case (cycles, ops) =>
        val pipe     = Module(new EXUDelayPipe(cycles, in.bits.cloneType, params))
        val selected = ops.map { case (kind, _) => fu === kind.U }.reduce(_ || _)
        pipe.io.flush     := io.flush
        pipe.io.enq.valid := in.fire && selected && !IssueUtils.needFlush(in.bits.robIdx, io.flush)
        pipe.io.enq.bits  := in.bits
        pipe.io.out
      }
      in.ready := true.B
      val live  = VecInit(pipes.map(_.valid))
      out.valid                                   := live.asUInt.orR
      out.bits.fromFull(evaluate(Mux1H(pipes.map(_.valid), pipes.map(_.bits)), out.valid))
      when(in.valid)(assert(exu.isFixedFU(fu), s"unexpected fixed request for EXU $e"))
      when(out.valid)(assert(io.outReady(e), s"exu $e fixed result not accepted"))
      assert(PopCount(live) <= 1.U, s"exu $e multiple fixed results in one cycle")
      if (exu.splitUncertain) io.uncertainBusy(e) := splitBusy
    } else if (exu.memRole.nonEmpty && model != EXUModel.Stub) {
      // Backend connects these lanes directly to the external LSU.
      in.ready  := false.B
      out.valid := false.B
      out.bits  := 0.U.asTypeOf(out.bits)
      assert(!in.valid, "LSU request reached the DPI EXU")
    } else {
      require(exu.hasUncertainFU)
      val result = Wire(Decoupled(chiselTypeOf(out.bits)))
      val busy   = heldResult(in, result)
      result.ready        := io.outReady(e)
      out.valid           := result.valid
      out.bits            := result.bits
      io.uncertainBusy(e) := Mux(busy, exu.uncertainFUMask.U(FUType.Width.W), 0.U)
    }
  }
}
