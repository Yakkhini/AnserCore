// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.sim

import chisel3._
import chisel3.util._
import ansercore.{AnserModule, BackendFetchAction, BackendFrontendIO}
import ansercore.frontend.ftq.FTQPosition

private class SoftBackendDpi extends ExtModule(Map("PMP_ENTRIES" -> MMUControl.PMPEntries)) {
  val clock     = IO(Input(Clock()))
  val reset     = IO(Input(Bool()))
  val resetPC   = IO(Input(UInt(64.W)))
  val enable    = IO(Input(Bool()))
  val pc        = IO(Input(UInt(64.W)))
  val inst      = IO(Input(UInt(32.W)))
  val fault     = IO(Input(UInt(8.W)))
  val faultAddr = IO(Input(UInt(64.W)))
  val nextPC    = IO(Output(UInt(64.W)))
  val taken     = IO(Output(Bool()))
  val flush     = IO(Output(Bool()))
  val fencei    = IO(Output(Bool()))
  val sleeping  = IO(Output(Bool()))
  val privilege = IO(Output(UInt(8.W)))
  val mstatus   = IO(Output(UInt(64.W)))
  val satp      = IO(Output(UInt(64.W)))
  val pmp       = IO(Output(UInt(MMUControl.PMPWidth.W)))

  addResource("/sim/SoftBackendDpi.sv")
}

class SoftBackend extends AnserModule {
  val resetPC  = IO(Input(UInt(64.W)))
  val frontend = IO(new BackendFrontendIO)
  val control  = IO(Output(new MMUControl))

  private val dpi = Module(new SoftBackendDpi)

  // Hold the next lane until an interrupt wakes the hart.
  val lanes  = frontend.fromIFU
  val index  = RegInit(0.U(log2Ceil(DecodeWidth).W))
  val packet = lanes(index).bits
  val valid  = lanes(index).valid && !reset.asBool && !dpi.sleeping
  val last   = index === PopCount(lanes.map(_.valid)) - 1.U
  lanes.foreach(_.ready := valid && last)
  when(frontend.redirect.valid || (valid && last)) {
    index := 0.U
  }.elsewhen(valid) {
    index := index + 1.U
  }

  val position = Wire(new FTQPosition)
  position.ptr    := packet.ftqPtr
  position.offset := packet.endOffset
  frontend.predQuery.foreach(_.req := position)
  val pred = frontend.predQuery.head.resp
  val pc          = control.fetchAddress(Cat(pred.cfiPC, 0.U(InstOffsetWidth.W)))
  val rvc         = packet.inst(1, 0) =/= 3.U
  val fallThrough = pred.cfiPC + Mux(rvc, 1.U, 2.U)

  dpi.clock     := clock
  dpi.reset     := reset.asBool
  dpi.resetPC   := resetPC
  dpi.enable    := valid
  dpi.pc        := pc
  dpi.inst      := packet.inst
  dpi.fault     := packet.except.asUInt
  // A faulting slot is zero. Only a carried low halfword can still mark a 32-bit instruction.
  dpi.faultAddr := Mux(rvc, pc, pc + 2.U)

  // The DPI result and the matching FTQ prediction are visible after the same edge.
  val stepped         = RegNext(valid, false.B)
  val executed        = RegEnable(position, valid)
  val predictedPC     = RegEnable(Mux(pred.taken, pred.target, fallThrough), valid)
  val predictedTaken  = RegEnable(pred.taken, valid)
  val nextPC          = dpi.nextPC(vaddrWidth - 1, InstOffsetWidth)
  val wrongPrediction = predictedPC =/= nextPC || predictedTaken =/= dpi.taken
  val redirect        = stepped && (dpi.flush || wrongPrediction)
  frontend.redirect.valid                 := redirect
  frontend.redirect.bits.redirectPosition := executed
  frontend.redirect.bits.target           := nextPC
  frontend.redirect.bits.fetchAction      := Mux(
    dpi.taken || dpi.flush,
    BackendFetchAction.useTarget,
    BackendFetchAction.nextInst,
  )
  frontend.redirect.bits.mispredict       := wrongPrediction && !dpi.flush
  frontend.fencei                         := stepped && dpi.fencei

  // Let the FTQ shorten the redirected block before committing its last position.
  frontend.commit.valid := (stepped && !redirect) || RegNext(redirect, false.B)
  frontend.commit.bits  := executed

  control.privilege := dpi.privilege(1, 0)
  control.mpp       := dpi.mstatus(12, 11)
  control.mprv      := dpi.mstatus(17)
  control.sum       := dpi.mstatus(18)
  control.mxr       := dpi.mstatus(19)
  control.satp      := dpi.satp
  control.pmpcfg    := dpi.pmp(control.pmpcfg.getWidth - 1, 0).asTypeOf(control.pmpcfg)
  control.pmpaddr   := (dpi.pmp >> control.pmpcfg.getWidth).asTypeOf(control.pmpaddr)
}
