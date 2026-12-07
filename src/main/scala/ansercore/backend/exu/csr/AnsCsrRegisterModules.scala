package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams

class AnsCsrMstatus                                                                 extends AnsCsrRegister(AnsCsrCatalog.Mstatus) {
  val dirty = IO(Input(Bool()))
  local.set(AnsCsrLayouts.Status.FS, dirty, 3.U(2.W))
  // Fixed XLEN fields and SD are read views, not extra architectural registers.
  io.read := AnsCsrLayout.pack(definition.fields) { f =>
    if (f == AnsCsrLayouts.Status.SD) (reg(AnsCsrLayouts.Status.FS) === 3.U).asUInt
    else if (f.stored) reg(f)
    else f.reset.U(f.width.W)
  }
}
class AnsCsrFcsr                                                                    extends AnsCsrRegister(AnsCsrCatalog.Fcsr)    {
  val fflags = IO(Input(Valid(UInt(5.W))))
  for (f <- AnsCsrLayouts.Fcsr.flags) local.set(f, fflags.valid, reg(f) | fflags.bits(f.lsb))
}
class AnsCsrCounter(defn: AnsCsrDefinition, params: BundleParams, instret: Boolean) extends AnsCsrRegister(defn)                  {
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
