// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend

import chisel3._

import ansercore.BackendFrontendIO
import ansercore.FrontendMMUIO
import ansercore.frontend.bpu.BPU
import ansercore.frontend.bpu.BPUCtrl
import ansercore.frontend.ftq.FTQ
import ansercore.frontend.ifu.IFU
import ansercore.frontend.ifu.icache.ICacheL2IO

class Frontend extends FrontendModule {
  class FrontendIO extends FrontendBundle {
    val resetVector = Input(UInt(PCWidth.W))
    val mmu         = new FrontendMMUIO
    val backend     = Flipped(new BackendFrontendIO)
    val l2          = new ICacheL2IO
  }
  val io = IO(new FrontendIO)

  val bpu = Module(new BPU)
  val ftq = Module(new FTQ)
  val ifu = Module(new IFU)

  bpu.io.ctrl        := 0.U.asTypeOf(new BPUCtrl)
  bpu.io.resetVector := io.resetVector
  bpu.io.fromFTQ     <> ftq.io.toBPU
  bpu.io.toFTQ       <> ftq.io.fromBPU

  ftq.io.toIFU             <> ifu.io.fromFTQ
  ftq.io.fromIFU           <> ifu.io.toFTQ
  ftq.io.backend.commit    <> io.backend.commit
  ftq.io.backend.redirect  <> io.backend.redirect
  ftq.io.backend.predQuery <> io.backend.predQuery

  ifu.io.flush     := io.backend.redirect.valid
  ifu.io.fencei    := io.backend.fencei
  io.mmu           <> ifu.io.mmu
  ifu.io.toBackend <> io.backend.fromIFU
  io.l2            <> ifu.io.l2
}
