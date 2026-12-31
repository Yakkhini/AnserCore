// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams

class CSRMstatus                                                              extends CSRRegister(CSRCatalog.Mstatus) {
  val dirty = IO(Input(Bool()))
  local.set(CSRLayouts.Status.FS, dirty, 3.U(2.W))
  // Fixed XLEN fields and SD are read views, not extra architectural registers.
  io.read := CSRLayout.pack(definition.fields) { f =>
    if (f == CSRLayouts.Status.SD) (reg(CSRLayouts.Status.FS) === 3.U).asUInt
    else if (f.stored) reg(f)
    else f.reset.U(f.width.W)
  }
}
class CSRFCSR                                                                 extends CSRRegister(CSRCatalog.FCSR)    {
  val fflags = IO(Input(Valid(UInt(5.W))))
  for (f <- CSRLayouts.FCSR.flags) local.set(f, fflags.valid, reg(f) | fflags.bits(f.lsb))
}
class CSRCounter(defn: CSRDefinition, params: BundleParams, instret: Boolean) extends CSRRegister(defn)               {
  val control   = IO(Input(new Bundle {
    val inhibit = Bool()
    val retired = UInt(params.uop.retiredWidth(params.commitWidth).W)
  }))
  val field     = definition.fields.head
  val increment = if (instret) {
    // This is transaction bookkeeping, not a second copy of the counter.
    val ownRetirementPending = RegInit(false.B)
    val amount               = control.retired - Mux(ownRetirementPending && control.retired.orR, 1.U, 0.U)
    when(control.retired.orR)(ownRetirementPending := false.B)
    when(io.write.valid)(ownRetirementPending      := true.B)
    amount
  } else 1.U
  local.set(field, !control.inhibit, (reg(field) + increment)(63, 0))
}
