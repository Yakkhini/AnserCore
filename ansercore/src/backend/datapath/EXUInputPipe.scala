// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Operand capture after BypassNetwork. Fixed requests spend exactly one cycle here;
 * each uncertain group has a separate conservative request slot (no drain/refill).
 */
package ansercore.backend.datapath

import ansercore.backend.exu.{ExecKind, ExecRequest}
import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._
import ansercore.backend.issue.{EXUParams, IssueParams, IssueUtils}
import ansercore.backend.rename.RenameRedirect

class EXUInputPipeIO(val params: BundleParams, val exu: EXUParams) extends Bundle {
  val flush         = Input(Valid(new RenameRedirect(params)))
  val in            = Flipped(Decoupled(new ExecRequest(params, ExecKind.ports(exu.exuIdx))))
  val uncertainIn   = Flipped(
    MixedVec(
      exu.uncertainGroups.indices.map(i =>
        Decoupled(new ExecRequest(params, if (i == 0) ExecKind.DIV else ExecKind.Control))
      )
    )
  )
  val out           = Decoupled(new ExecRequest(params, ExecKind.ports(exu.exuIdx)))
  val uncertainOut  = MixedVec(
    exu.uncertainGroups.indices.map(i =>
      Decoupled(new ExecRequest(params, if (i == 0) ExecKind.DIV else ExecKind.Control))
    )
  )
  val uncertainBusy = Output(UInt(FUType.Width.W))
}

class EXUInputPipe(
  val params: BundleParams = BundleParams(),
  val exu:    EXUParams    = IssueParams.exuByIndex(0),
) extends Module {
  val io        = IO(new EXUInputPipeIO(params, exu))
  val inFlushed = IssueUtils.flushByIndex(io.in.bits.robIdx, io.flush)

  if (exu.splitUncertain || !exu.hasUncertainFU) {
    val valid = RegInit(false.B)
    val bits  = Reg(chiselTypeOf(io.out.bits))
    valid        := io.in.fire && !inFlushed
    when(io.in.fire)(bits := io.in.bits)
    io.out.valid := valid && !IssueUtils.flushByIndex(bits.robIdx, io.flush)
    io.out.bits  := bits
    io.in.ready  := true.B
    when(io.out.valid)(assert(io.out.ready, "fixed EXU input must be accepted on schedule"))
  } else {
    // Remaining uncertain-only owners (FP DIV and memory) keep their existing scope.
    require(!exu.hasCertainFU)
    io.in.ready  := false.B
    io.out.valid := false.B
    io.out.bits  := 0.U.asTypeOf(io.out.bits)
  }

  val groups =
    if (exu.splitUncertain) exu.uncertainGroups
    else if (exu.hasUncertainFU) Seq(exu.fuTypes)
    else Seq.empty
  val busy   = groups.zipWithIndex.map { case (fus, i) =>
    val out     = if (exu.splitUncertain) io.uncertainOut(i) else io.out
    val in      = if (exu.splitUncertain) io.uncertainIn(i) else io.in
    val valid   = RegInit(false.B)
    val bits    = Reg(chiselTypeOf(out.bits))
    val flushed = IssueUtils.flushByIndex(bits.robIdx, io.flush)
    out.valid := valid && !flushed
    out.bits  := bits
    in.ready  := !valid || flushed
    when(in.fire && !IssueUtils.flushByIndex(in.bits.robIdx, io.flush)) {
      valid                                         := true.B
      bits                                          := in.bits
      if (exu.memRole.nonEmpty) bits.dependency.get := IssueUtils.shiftLoadDependency(in.bits.dependency.get)
    }.otherwise {
      if (exu.memRole.nonEmpty) bits.dependency.get := IssueUtils.shiftLoadDependency(bits.dependency.get)
      when(flushed || out.fire)(valid := false.B)
    }
    Mux(valid && !flushed, fus.reduce(_ | _).U(FUType.Width.W), 0.U(FUType.Width.W))
  }
  io.uncertainBusy := busy.foldLeft(0.U(FUType.Width.W))(_ | _)
}
