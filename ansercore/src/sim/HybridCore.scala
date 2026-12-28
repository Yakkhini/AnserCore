// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.sim

import chisel3._
import ansercore.AnserModule
import ansercore.frontend.Frontend
import ansercore.soc.ICacheToAXI
import ansercore.soc.axi.{AXI4MasterIO, AXI4Params}

class HybridCore(bus: AXI4Params, resetPC: Long) extends AnserModule {
  val axi      = IO(new AXI4MasterIO(bus))
  val frontend = Module(new Frontend)
  val backend  = Module(new SoftBackend)
  val mmu      = Module(new SoftMMU)
  val bridge   = Module(new ICacheToAXI(bus))

  // Frontend PCs count halfwords; the software hart takes a byte address.
  frontend.io.resetVector := (resetPC >>> InstOffsetWidth).U(PCWidth.W)
  backend.resetPC         := resetPC.U
  backend.frontend        <> frontend.io.backend
  mmu.control             := backend.control
  mmu.frontend            <> frontend.io.mmu
  bridge.io.icache        <> frontend.io.l2
  axi                     <> bridge.io.axi
}
