// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

import ansercore.backend.Bundles._
import ansercore.backend.exu.{ExecKind, ExecRequest}
import chisel3._
import chisel3.util._

/** Instruction semantics only; address existence and all views come from actual register bindings. */
class CSRReadWrite(params: BundleParams) extends Module {
  val io      = IO(new Bundle {
    val request = Input(new ExecRequest(params, ExecKind.CSR))
    val access  = Input(new CSRAccessResult)
    val address = Output(UInt(12.W))
    val read    = Output(Bool())
    val write   = Output(Bool())
    val rdata   = Output(UInt(64.W))
    val wdata   = Output(UInt(64.W))
  })
  import CSRField.CSRCommand
  val in      = io.request.full
  val access  = CSROpType.isCSRAccess(in.fuOpType)
  val command = CSROpType.csrCmd(in.fuOpType)
  io.address := in.imm(11, 0)
  io.write   := access && (command === CSRCommand.Write.U || in.instr(19, 15) =/= 0.U)
  io.read    := access && (command =/= CSRCommand.Write.U || in.instr(11, 7) =/= 0.U)
  io.rdata   := io.access.read
  val source = Mux(CSROpType.needImm(in.fuOpType), in.instr(19, 15), in.src(0))
  io.wdata := MuxLookup(command, source)(
    Seq(CSRCommand.SetBits.U -> (io.access.rmw | source), CSRCommand.ClearBits.U -> (io.access.rmw & ~source))
  )
}
