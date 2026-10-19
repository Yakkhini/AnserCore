// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu

import chisel3._
import ansercore.backend.Bundles._

/** Side-effect-free combinational evaluation. The simulator may repeat calls while settling a cycle. */
private[exu] class ExuDpi extends ExtModule {
  val enable    = IO(Input(Bool()))
  val fu        = IO(Input(UInt(32.W)))
  val op        = IO(Input(UInt(32.W)))
  val src0      = IO(Input(UInt(64.W)))
  val src1      = IO(Input(UInt(64.W)))
  val src2      = IO(Input(UInt(64.W)))
  val pc        = IO(Input(UInt(64.W)))
  val imm       = IO(Input(UInt(64.W)))
  val instr_len = IO(Input(UInt(8.W)))
  val rm        = IO(Input(UInt(8.W)))
  val fli       = IO(Input(UInt(8.W)))
  val data      = IO(Output(UInt(64.W)))
  val taken     = IO(Output(Bool()))
  val target    = IO(Output(UInt(64.W)))
  val fflags    = IO(Output(UInt(8.W)))
  val status    = IO(Output(UInt(8.W)))

  setInline(
    "ExuDpi.sv",
    """module ExuDpi(
      |  input logic enable,
      |  input int unsigned fu, op,
      |  input longint unsigned src0, src1, src2, pc, imm,
      |  input byte unsigned instr_len, rm, fli,
      |  output longint unsigned data,
      |  output bit taken,
      |  output longint unsigned target,
      |  output byte unsigned fflags, status
      |);
      |  import "DPI-C" function void anser_exu_eval(
      |    input int unsigned fu, op,
      |    input longint unsigned src0, src1, src2, pc, imm,
      |    input byte unsigned instr_len, rm, fli,
      |    output longint unsigned data,
      |    output bit taken,
      |    output longint unsigned target,
      |    output byte unsigned fflags, status
      |  );
      |  always_comb begin
      |    data = '0;
      |    taken = '0;
      |    target = '0;
      |    fflags = '0;
      |    status = '0;
      |    if (enable)
      |      anser_exu_eval(fu, op, src0, src1, src2, pc, imm, instr_len, rm, fli,
      |                     data, taken, target, fflags, status);
      |  end
      |endmodule
      |""".stripMargin,
  )
}

private[exu] object ExuDpi {
  def compute(req: ExecRequest, uop: ExuInput, live: Bool): FuValue = {
    require(req.params.xlen == 64 && req.params.pcWidth == 64, "the EXU DPI ABI requires RV64")
    val dpi = Module(new ExuDpi)
    dpi.enable    := live
    dpi.fu        := uop.fuType
    dpi.op        := uop.fuOpType
    dpi.src0      := uop.src(0)
    dpi.src1      := uop.src(1)
    dpi.src2      := req.src.get.lift(2).getOrElse(0.U)
    // Only BJU carries a PC and packed offset. U-type ALU operands are already expanded.
    dpi.pc        := uop.pc
    dpi.imm       := ImmPacking.extend(uop.imm, uop.immType, 64)
    dpi.instr_len := uop.nextPcOffset(7, 0)
    dpi.rm        := req.rm.getOrElse(0.U)
    dpi.fli       := req.fli.getOrElse(0.U)
    when(live) {
      assert(
        dpi.status === 0.U,
        p"EXU DPI failure status=${dpi.status} fu=${uop.fuType} op=${uop.fuOpType} rob=${uop.robIdx}",
      )
    }
    FuValue(dpi.data, dpi.taken, dpi.target, dpi.fflags(4, 0))
  }
}
