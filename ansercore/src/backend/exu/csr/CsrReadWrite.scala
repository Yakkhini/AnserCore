// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

import ansercore.backend.Bundles._
import ansercore.backend.exu.{ExecKind, ExecRequest}
import chisel3._
import chisel3.util._

/** Instruction semantics only; address existence and all views come from actual register bindings. */
class CsrReadWrite(params: BundleParams) extends Module {
  val io      = IO(new Bundle {
    val request = Input(new ExecRequest(params, ExecKind.csr))
    val access  = Input(new CsrAccessResult)
    val address = Output(UInt(12.W))
    val read    = Output(Bool())
    val write   = Output(Bool())
    val rdata   = Output(UInt(64.W))
    val wdata   = Output(UInt(64.W))
  })
  import CsrField.CsrCommand
  val in      = io.request.full
  val access  = CSROpType.isCsrAccess(in.fuOpType)
  val command = CSROpType.csrCmd(in.fuOpType)
  io.address := in.imm(11, 0)
  io.write   := access && (command === CsrCommand.Write.U || in.instr(19, 15) =/= 0.U)
  io.read    := access && (command =/= CsrCommand.Write.U || in.instr(11, 7) =/= 0.U)
  io.rdata   := io.access.read
  val source = Mux(CSROpType.needImm(in.fuOpType), in.instr(19, 15), in.src(0))
  io.wdata := MuxLookup(command, source)(
    Seq(CsrCommand.SetBits.U -> (io.access.rmw | source), CsrCommand.ClearBits.U -> (io.access.rmw & ~source))
  )
}
