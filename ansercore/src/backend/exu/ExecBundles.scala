// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu

import ansercore.backend.BackendParameters.ftqParameters

import ansercore.frontend.ftq.FTQPtr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

class BranchPrediction(val params: BundleParams) extends Bundle {
  val valid  = Bool()
  val taken  = Bool()
  val target = UInt(params.pcWidth.W)
}

/** Consumer shapes are static: no unused field is present in a held request. */
object ExecKind {
  val ALU     = "alu"
  val MUL     = "mul"
  val BJU     = "bju"
  val FP      = "fp"
  val FP2     = "fp2"
  val FDIV    = "fdiv"
  val DIV     = "div"
  val CSR     = "csr"
  val Fence   = "fence"
  val Control = "control"
  val Load    = "load"
  val STA     = "sta"
  val STD     = "std"
  val ports   = Seq(ALU, MUL, ALU, MUL, ALU, BJU, FP, FDIV, FP2, Load, Load, STA, STD)
}
class ExecRequest(val params: BundleParams, val kind: String) extends Bundle {
  import ExecKind._
  require((ports ++ Seq(DIV, CSR, Fence, Control)).contains(kind), s"unknown execution request kind: $kind")
  private val mem            = Set(Load, STA, STD)(kind)
  private val fpKind         = Set(FP, FP2, FDIV)(kind)
  private val operands       = if (kind == FP || kind == FP2) 3 else if (Set(ALU, MUL, DIV, BJU, FDIV)(kind)) 2 else 0
  val robIdx                 = UInt(params.robIndexWidth.W)
  val robUopIdx              = UInt(params.uop.uopIndexWidth.W)
  val op                     = Option.when(kind != STD)(FUOpType())
  val src                    = Option.when(operands > 0)(Vec(operands, UInt(params.xlen.W)))
  val pdest                  = Option.when(!Set(Control, Fence, STD)(kind))(UInt(params.physicalRegWidth.W))
  val wen                    = Option.when(!Set(Control, Fence, STD)(kind))(Bool())
  val fpWen                  = Option.when(Set(FP, FP2, Load, STA)(kind))(Bool())
  val localFU                = Option.when(Set(MUL, BJU, FP, FP2)(kind))(UInt((if (kind == FP) 2 else 1).W))
  val prediction             = Option.when(kind == BJU)(new BranchPrediction(params))
  val pc                     = Option.when(kind == BJU)(UInt(params.pcWidth.W))
  val imm                    = Option.when(kind == BJU)(UInt(ImmPacking.Width.W))
  val isRVC                  = Option.when(kind == BJU)(Bool())
  val ftqPtr                 = Option.when(kind == BJU)(new FTQPtr)
  val ftqOffset              = Option.when(kind == BJU)(UInt(params.ftqOffsetWidth.W))
  val rm                     = Option.when(fpKind)(UInt(3.W))
  val fli                    = Option.when(kind == FP || kind == FP2)(UInt(5.W))
  val raw                    = Option.when(kind == CSR)(UInt(32.W))
  val rs1                    = Option.when(kind == CSR || kind == Load || kind == STA)(UInt(params.xlen.W))
  val displacement           = Option.when(kind == Load || kind == STA)(UInt(12.W))
  val storeData              = Option.when(kind == STD)(UInt(params.xlen.W))
  val lqIdx                  = Option.when(kind == Load || kind == STA)(UInt(params.queueIndexWidth.W))
  val sqIdx                  = Option.when(mem)(UInt(params.queueIndexWidth.W))
  val dependency             = Option.when(mem)(Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W)))
  val atomic                 = Option.when(kind == STA)(Bool())
  val aqrl                   = Option.when(kind == STA)(UInt(2.W))
  val controlIsFence         = Option.when(kind == Control)(Bool())
  private val fenceBodyWidth = 2 * params.xlen + 14
  private val csrBodyWidth   = params.xlen + 32 + params.physicalRegWidth + 1
  val controlBody            = Option.when(kind == Control || kind == Fence)(UInt(math.max(fenceBodyWidth, csrBodyWidth).W))

  // Named combinational views for the maintenance consumer; no duplicate storage.
  def fenceRs1: UInt        = controlBody.get(fenceBodyWidth - 1, params.xlen + 14)
  def fenceRs2: UInt        = controlBody.get(params.xlen + 13, 14)
  def fenceFMPredSucc: UInt = controlBody.get(13, 2)
  def fenceRs1IsZero: Bool  = controlBody.get(1)
  def fenceRs2IsZero: Bool  = controlBody.get(0)

  def fromFull(in: EXUInput, frm: UInt = 0.U): Unit = {
    robIdx    := in.robIdx
    robUopIdx := in.robUopIdx
    op.foreach(_ := in.fuOpType)
    src.foreach(s => s.zipWithIndex.foreach { case (d, i) => d := in.src(i) })
    pdest.foreach(_ := in.pdest)
    wen.foreach(_ := (if (kind == FDIV) in.fpWen else in.intWen))
    fpWen.foreach(_ := in.fpWen)
    localFU.foreach(_ := (kind match {
      case "mul" => (in.fuType === FUType.BKU.U).asUInt
      case "bju" => (in.fuType === FUType.JMP.U).asUInt
      case "fp2" => (in.fuType === FUType.FMAC.U).asUInt
      case _     => Mux(in.fuType === FUType.FMAC.U, 1.U, Mux(in.fuType === FUType.FCVT.U, 2.U, 0.U))
    }))
    prediction.foreach { p =>
      p.valid  := in.predictValid
      p.taken  := in.predictTaken
      p.target := in.predictTarget
    }
    pc.foreach(_ := in.pc)
    imm.foreach(_ := in.imm)
    isRVC.foreach(_ := in.nextPCOffset === 2.U)
    ftqPtr.foreach(_ := in.ftqPtr)
    ftqOffset.foreach(_ := in.ftqOffset)
    rm.foreach(_ := Mux(in.instr(14, 12) === 7.U, frm, in.instr(14, 12)))
    fli.foreach(_ := in.imm(4, 0))
    raw.foreach(_ := in.instr)
    rs1.foreach(_ := in.src(0))
    displacement.foreach(_ := in.imm(11, 0))
    storeData.foreach(_ := in.src(0))
    lqIdx.foreach(_ := in.lqIdx)
    sqIdx.foreach(_ := in.sqIdx)
    dependency.foreach(_ := in.loadDependency)
    atomic.foreach(_ := FUType.isAtomic(in.fuType))
    aqrl.foreach(_ := in.instr(26, 25))
    controlIsFence.foreach(_ := in.fuType === FUType.Fence.U)
    controlBody.foreach { b =>
      val fenceBody = Cat(in.src(0), in.src(1), in.instr(31, 20), in.instr(19, 15) === 0.U, in.instr(24, 20) === 0.U)
      val csrBody   = Cat(in.src(0), in.instr, in.pdest, in.intWen)
      b := (if (kind == Fence) fenceBody else Mux(in.fuType === FUType.Fence.U, fenceBody, csrBody))
    }
  }

  /** Stateless adapter for the bring-up FU model; never register this view. */
  def full: EXUInput = {
    val out = WireInit(0.U.asTypeOf(new EXUInput(params, ExecutionUnitParams(numRegSrc = params.numSrc))))
    out.robIdx       := robIdx
    out.robUopIdx    := robUopIdx
    out.fuOpType     := op.getOrElse(0.U)
    src.foreach(s => s.zipWithIndex.foreach { case (d, i) => out.src(i) := d })
    out.pdest        := pdest.getOrElse(0.U)
    out.intWen       := (if (kind == FDIV) false.B else wen.getOrElse(false.B))
    out.fpWen        := (if (kind == FDIV) wen.get else fpWen.getOrElse(false.B))
    out.fuType       := (kind match {
      case "alu"     => FUType.ALU.U
      case "mul"     => Mux(localFU.get === 0.U, FUType.MUL.U, FUType.BKU.U)
      case "div"     => FUType.DIV.U
      case "bju"     => Mux(localFU.get === 0.U, FUType.BRH.U, FUType.JMP.U)
      case "fp"      => Mux(localFU.get === 1.U, FUType.FMAC.U, Mux(localFU.get === 2.U, FUType.FCVT.U, FUType.FALU.U))
      case "fp2"     => Mux(localFU.get === 1.U, FUType.FMAC.U, FUType.FALU.U)
      case "fdiv"    => FUType.FDIV.U
      case "csr"     => FUType.CSR.U
      case "fence"   => FUType.Fence.U
      case "control" => Mux(controlIsFence.get, FUType.Fence.U, FUType.CSR.U)
      case "load"    => FUType.LDU.U
      case "sta"     => Mux(atomic.get, FUType.MOU.U, FUType.STU.U)
      case _         => FUType.STU.U
    })
    prediction.foreach { p =>
      out.predictValid  := p.valid
      out.predictTaken  := p.taken
      out.predictTarget := p.target
    }
    out.pc           := pc.getOrElse(0.U)
    out.imm          := imm.getOrElse(displacement.getOrElse(0.U))
    out.nextPCOffset := Mux(isRVC.getOrElse(false.B), 2.U, 4.U)
    out.ftqPtr       := ftqPtr.getOrElse(0.U.asTypeOf(out.ftqPtr))
    out.ftqOffset    := ftqOffset.getOrElse(0.U)
    out.immType      := (if (kind == BJU)
                      Mux(localFU.get === 0.U, ImmType.B.U, Mux(op.get === JumpOpType.jalr, ImmType.I.U, ImmType.J.U))
                    else 0.U)
    raw.foreach { r =>
      out.instr := r
      out.imm   := r(31, 20)
    }
    rs1.foreach(out.src(0) := _)
    storeData.foreach(out.src(0) := _)
    out.lqIdx        := lqIdx.getOrElse(0.U)
    out.sqIdx        := sqIdx.getOrElse(0.U)
    dependency.foreach(out.loadDependency := _)
    rm.foreach(r => out.instr := r << 12)
    fli.foreach { f => out.instr := (rm.get << 12) | (f << 15); out.imm := f }
    controlBody.foreach { b =>
      val fenceSelected = controlIsFence.getOrElse(true.B)
      out.src(0) := Mux(fenceSelected, fenceRs1, b(csrBodyWidth - 1, 33 + params.physicalRegWidth))
      out.src(1) := Mux(fenceSelected, fenceRs2, 0.U)
      out.instr  := Mux(
        fenceSelected,
        (b(13, 2) << 20) | (Mux(b(1), 0.U, 1.U) << 15) | (Mux(b(0), 0.U, 1.U) << 20),
        b(32 + params.physicalRegWidth, 1 + params.physicalRegWidth),
      )
      out.imm    := Mux(fenceSelected, 0.U, b(32 + params.physicalRegWidth, 21 + params.physicalRegWidth))
      out.pdest  := Mux(fenceSelected, 0.U, b(params.physicalRegWidth, 1))
      out.intWen := !fenceSelected && b(0)
    }
    out
  }
}

/** PRF result and optional completion effects, shaped for the producing unit. */
class ExecResult(val params: BundleParams, val kind: String) extends Bundle {
  require(Set("int", "fp", "fdiv", "bju", "control")(kind), s"unknown execution result kind: $kind")
  val robIdx                        = UInt(params.robIndexWidth.W)
  val robUopIdx                     = UInt(params.uop.uopIndexWidth.W)
  val pdest                         = UInt(params.physicalRegWidth.W)
  val data                          = Vec(1, UInt(params.xlen.W)) // control: normal data OR tval
  val intField                      = Option.when(kind != "fdiv")(Bool())
  val fpField                       = Option.when(kind == "fp" || kind == "fdiv")(Bool())
  val flags                         = Option.when(kind == "fp" || kind == "fdiv")(Valid(UInt(5.W)))
  val branchTarget                  = Option.when(kind == "bju")(UInt(params.pcWidth.W))
  val branchTaken                   = Option.when(kind == "bju")(Bool())
  val branchAccessFault             = Option.when(kind == "bju")(Bool())
  val branchPageFault               = Option.when(kind == "bju")(Bool())
  val branchRedirect                = Option.when(kind == "bju")(Bool())
  val anchorPtr                     = Option.when(kind == "bju")(new FTQPtr)
  val anchorOffset                  = Option.when(kind == "bju")(UInt(params.ftqOffsetWidth.W))
  val exception                     = Option.when(kind == "control")(UInt(params.exceptionBits.W))
  val flush                         = Option.when(kind == "control")(Bool())
  def intWen: Bool                  = intField.getOrElse(false.B)
  def fpWen: Bool                   = fpField.getOrElse(false.B)
  def exceptionBits: UInt           = exception.getOrElse(0.U(params.exceptionBits.W))
  def replayInst: Bool              = false.B
  def commitSelfFlush: Bool         = flush.getOrElse(false.B)
  def writeFPFlags: Bool            = flags.map(_.valid).getOrElse(false.B)
  def fpFlags: UInt                 = flags.map(_.bits).getOrElse(0.U(5.W))
  def hasException: Bool            = exceptionBits.orR
  def trapValue: UInt               = data(0)
  def fromFull(in: EXUOutput): Unit = {
    robIdx    := in.robIdx
    robUopIdx := in.robUopIdx
    pdest     := in.pdest
    data      := in.data
    intField.foreach(_ := in.intWen)
    fpField.foreach(_ := in.fpWen)
    flags.foreach { f =>
      f.valid := in.writeFPFlags
      f.bits  := in.fpFlags
    }
    branchTarget.foreach(_ := in.resolvedNextPC.bits)
    branchRedirect.foreach(_ := in.redirect.valid)
    branchTaken.foreach(_ := in.redirect.bits.taken)
    branchAccessFault.foreach(_ := in.redirect.bits.targetAccessFault)
    branchPageFault.foreach(_ := in.redirect.bits.targetPageFault)
    anchorPtr.foreach(_ := in.ftqPtr)
    anchorOffset.foreach(_ := in.ftqOffset)
    exception.foreach(_ := in.exceptionBits)
    flush.foreach(_ := in.commitSelfFlush)
    exception.foreach(_ => data(0) := Mux(in.exceptionBits.orR, in.trapValue, in.data(0)))
  }
  def full: EXUOutput               = {
    val out = WireInit(0.U.asTypeOf(new EXUOutput(params, ExecutionUnitParams())))
    out.robIdx          := robIdx
    out.robUopIdx       := robUopIdx
    out.pdest           := pdest
    out.data            := data
    out.intWen          := intWen
    out.fpWen           := fpWen
    out.exceptionBits   := exceptionBits
    out.hasException    := exceptionBits.orR
    out.trapValue       := data(0)
    out.commitSelfFlush := commitSelfFlush
    out.writeFPFlags    := writeFPFlags
    out.fpFlags         := fpFlags
    out.fuType          := (if (kind == "fdiv") FUType.FDIV.U else if (kind == "fp") FUType.FALU.U else FUType.ALU.U)
    branchTarget.foreach { t =>
      out.resolvedNextPC.valid := true.B
      out.resolvedNextPC.bits  := t
      out.redirect.bits.target := t
    }
    branchRedirect.foreach(out.redirect.valid := _)
    branchTaken.foreach(out.redirect.bits.taken := _)
    branchAccessFault.foreach(out.redirect.bits.targetAccessFault := _)
    branchPageFault.foreach(out.redirect.bits.targetPageFault := _)
    anchorPtr.foreach(out.ftqPtr := _)
    anchorOffset.foreach(out.ftqOffset := _)
    out
  }
}
object ExecResult {
  val ports = Seq("int", "int", "int", "int", "int", "bju", "fp", "fdiv", "fp", "int", "int", "int", "int")
}

/** Combinational projection after operand selection; each held request has exactly its consumer's shape. */
object ExecRouting {
  def apply(
    in:        EXUInput,
    valid:     Bool,
    frm:       UInt,
    exu:       ansercore.backend.issue.EXUParams,
    fixed:     DecoupledIO[ExecRequest],
    uncertain: Seq[DecoupledIO[ExecRequest]],
  ): Bool = {
    fixed.bits.fromFull(in, frm)
    if (exu.splitUncertain) {
      val isFixed = exu.isFixedFU(in.fuType)
      fixed.valid := valid && isFixed
      val ready = uncertain.zip(exu.uncertainGroups).map { case (out, fus) =>
        val selected = fus.map(f => in.fuType === f.U).reduce(_ || _)
        out.valid := valid && selected
        out.bits.fromFull(in, frm)
        selected && out.ready
      }
      (isFixed && fixed.ready) || ready.reduce(_ || _)
    } else {
      fixed.valid := valid
      fixed.ready
    }
  }
}
