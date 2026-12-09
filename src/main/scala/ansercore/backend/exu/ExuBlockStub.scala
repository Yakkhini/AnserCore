/* Bring-up EXU stubs; the full ExuBlock follows the EXU_FU design. Fixed latency uses a combinational zero-cycle
 * result or N-stage delay. Uncertain operations own independent holding slots until outReady. MUL0 fixed MUL/BKU
 * and DIV/CSR/FENCE can be in flight together. FEX0/FEX2 compare/classify/F2I integer results use fixed slots.
 * WbDataPath owns writeback arbitration.
 */
package ansercore.backend.exu

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.{IssueParams, IssueUtils}
import ansercore.backend.rename.RenameRedirect

class ExuDelayPipe(val depth: Int, gen: ExecRequest, val params: BundleParams = BundleParams()) extends Module {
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

class ExuBlockStubIO(val params: BundleParams = BundleParams()) extends Bundle {
  val flush = Input(Valid(new RenameRedirect(params)))
  val in    =
    MixedVec(ExecKind.ports.map(k => Flipped(Decoupled(new ExecRequest(params, k)))))
  val out   = MixedVec(ExecResult.ports.map(k => Valid(new ExecResult(params, k))))

  /** WbDataPath acceptance; uncertain results hold while outReady is low. */
  val outReady = Vec(IssueParams.nExu, Input(Bool()))

  val control       = Decoupled(new ExecRequest(params, ExecKind.control))
  val controlResult = Flipped(Decoupled(new ExecResult(params, "control")))

  val uncertainBusy = Vec(IssueParams.nExu, Output(UInt(FuType.width.W)))
  val uncertainIn   = MixedVec(
    Seq(ExecKind.div, ExecKind.control).map(k => Flipped(Decoupled(new ExecRequest(params, k))))
  )
  val uncertainOut  = Decoupled(new ExecResult(params, "control"))

}

class ExuBlockStub(val params: BundleParams = BundleParams(), val externalControl: Boolean = false) extends Module {
  val io = IO(new ExuBlockStubIO(params))

  def makeOut(uop: ExuInput): ExuOutput = {
    val out = WireInit(0.U.asTypeOf(new ExuOutput(params, ExecutionUnitParams())))
    out.data(0)         := uop.src(0) + uop.src(1)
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
    val sequential = uop.pc + uop.nextPcOffset
    val offset     = ImmPacking.extend(uop.imm, uop.immType, params.xlen)
    when(uop.fuType === FuType.alu.U && uop.immType === ImmType.u.U && uop.instr(6, 0) === "b0010111".U) {
      out.data(0) := uop.pc + offset
    }
    val jump       = uop.fuType === FuType.jmp.U
    val branch     = uop.fuType === FuType.brh.U
    val comparison = MuxLookup(BRUOpType.cmpType(uop.fuOpType), uop.src(0) === uop.src(1))(
      Seq(2.U -> (uop.src(0).asSInt < uop.src(1).asSInt), 4.U -> (uop.src(0) < uop.src(1)))
    )
    val taken      = comparison ^ BRUOpType.isInvert(uop.fuOpType)
    val jumpTarget =
      Mux(uop.fuOpType === JumpOpType.jalr, (uop.src(0) + offset) & (~1.U(params.pcWidth.W)), uop.pc + offset)
    val actual     = Mux(jump, jumpTarget, Mux(taken, uop.pc + offset, sequential))
    when(jump || branch) {
      out.resolvedNextPc.valid := true.B
      out.resolvedNextPc.bits  := actual
      out.data(0)              := sequential
      val accessFault = ansercore.utils.AnsAddress.bareFault(actual)
      out.redirect.valid                  := !uop.predictValid || (jump || taken) =/= uop.predictTaken ||
        actual =/= uop.predictTarget || accessFault
      out.redirect.bits.taken             := jump || taken
      // The current CSR implements Bare only; Sv39/Sv48 checks are connected when satp is implemented.
      out.redirect.bits.targetAccessFault := accessFault
      out.redirect.bits.target            := actual
    }
    out
  }

  // Stub computes on acceptance, then retains the complete result until completion.
  def heldResult(in: DecoupledIO[ExecRequest], out: DecoupledIO[ExecResult]): Bool = {
    val valid   = RegInit(false.B)
    val result  = Reg(chiselTypeOf(out.bits))
    val flushed = IssueUtils.needFlush(result.robIdx, io.flush)
    in.ready  := !valid || flushed
    out.valid := valid && !flushed
    out.bits  := result
    when(in.fire && !IssueUtils.needFlush(in.bits.robIdx, io.flush)) {
      valid := true.B
      result.fromFull(makeOut(in.bits.full))
    }.elsewhen(flushed || out.fire) {
      valid := false.B
    }
    valid && !flushed
  }
  val arb                                                                          = Module(new UncertainCompletionArbiter(params))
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
        when(in.fire) { occupied := true.B; owner := in.bits.robIdx }
        when(io.controlResult.fire)(occupied := false.B)
        when(occupied && IssueUtils.needFlush(owner, io.flush)) {
          assert(false.B, "non-speculative control operation cannot be flushed before completion")
        }
        occupied
      } else heldResult(in, arb.io.in(i))
      Mux(busy, IssueParams.uncertainOwner.uncertainGroups(i).reduce(_ | _).U(FuType.width.W), 0.U(FuType.width.W))
    }
    .reduce(_ | _)

  for (e <- 0 until IssueParams.nExu) {
    val exu                            = IssueParams.exuByIndex(e)
    // Fixed-latency pipeline.
    val fixedLatencyMap: Map[Int, Int] = exu.fuConfigs.flatMap { cfg =>
      cfg.latency.value.map(lat => cfg.fuType -> lat)
    }.toMap
    val fixedLatSet                    = fixedLatencyMap.values.toSet

    val latSel = fixedLatencyMap.toSeq.map { case (fu, lat) => (io.in(e).bits.full.fuType === fu.U, lat.U) }
    val lat    = if (latSel.nonEmpty) Mux1H(latSel) else 0.U

    val fixedPipes = fixedLatSet.toSeq.sorted.map { d =>
      d -> Module(new ExuDelayPipe(d, io.in(e).bits.cloneType, params))
    }
    fixedPipes.foreach { case (d, pipe) =>
      pipe.io.flush     := io.flush
      pipe.io.enq.valid := io.in(e).fire && exu.isFixedFu(io.in(e).bits.full.fuType) && lat === d.U &&
        !IssueUtils.needFlush(io.in(e).bits.robIdx, io.flush)
      pipe.io.enq.bits  := io.in(e).bits
    }

    val fixedValid =
      if (fixedPipes.isEmpty) false.B
      else VecInit(fixedPipes.map(_._2.io.out.valid)).asUInt.orR
    val fixedUop   =
      if (fixedPipes.isEmpty) 0.U.asTypeOf(io.in(e).bits)
      else Mux1H(fixedPipes.map(_._2.io.out.valid), fixedPipes.map(_._2.io.out.bits))
    val fixedOut   = makeOut(fixedUop.full)

    io.in(e).ready      := true.B
    io.out(e).valid     := fixedValid
    io.out(e).bits.fromFull(fixedOut)
    io.uncertainBusy(e) := 0.U
    if (exu.splitUncertain) {
      io.uncertainBusy(e) := splitBusy
      when(io.in(e).valid)(assert(exu.isFixedFu(io.in(e).bits.full.fuType)))
    } else if (exu.hasUncertainFu) {
      require(!exu.hasCertainFu)
      val result = Wire(Decoupled(new ExecResult(params, ExecResult.ports(e))))
      val busy   = heldResult(io.in(e), result)
      result.ready        := io.outReady(e)
      io.out(e).valid     := result.valid
      io.out(e).bits      := result.bits
      io.uncertainBusy(e) := Mux(busy, exu.uncertainFuMask.U(FuType.width.W), 0.U)
    }

    // Fixed results must be accepted in their scheduled slot, including FEX integer results.
    when(fixedValid) {
      assert(io.outReady(e), s"exu $e fixed result not accepted")
    }
    if (fixedPipes.nonEmpty) {
      when(PopCount(VecInit(fixedPipes.map(_._2.io.out.valid))) > 1.U) {
        assert(false.B, s"exu $e multiple fixed results in one cycle")
      }
    }

  }
}
