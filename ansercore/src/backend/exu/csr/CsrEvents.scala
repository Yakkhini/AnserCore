// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams
import CsrLayouts.Status

/** Combinational values for EPC/cause/tval updates; the destination CSRs own the storage. */
class CsrTrapPayload                                             extends Bundle                          {
  val epc   = UInt(64.W)
  val cause = UInt(64.W)
  val tval  = UInt(64.W)
}
class CsrEventOutput(fields: Seq[CsrFieldDef], pcWidth: Int)     extends Bundle                          {
  val status    = new CsrUpdate(fields)
  val privilege = Valid(UInt(2.W))
  val target    = Valid(UInt(pcWidth.W))
}
class CsrTrapEventOutput(fields: Seq[CsrFieldDef], pcWidth: Int) extends CsrEventOutput(fields, pcWidth) {
  val payload = Valid(new CsrTrapPayload)
}

/** Shared xRET port shape with separate old-state and updated-field sets. */
class CsrXretEventIO(
  inputFields:  Seq[CsrFieldDef],
  outputFields: Seq[CsrFieldDef],
  pcWidth:      Int,
) extends Bundle {
  val valid  = Input(Bool())
  val status = Input(new CsrBundle(inputFields))
  val epc    = Input(UInt(64.W))
  val out    = Output(new CsrEventOutput(outputFields, pcWidth))
}

/** RISC-V ISA 20260917 #otherpriv; event valid means accepted, not merely decoded. */
class CsrMretEvent(pcWidth: Int) extends Module {
  val io        = IO(new CsrXretEventIO(Seq(Status.MPP, Status.MPIE, Status.MPRV), Status.mret, pcWidth))
  val privilege = io.status(Status.MPP)
  io.out.status.set(Status.MIE, io.valid, io.status(Status.MPIE))
  io.out.status.set(Status.MPIE, io.valid, 1.U(1.W))
  io.out.status.set(Status.MPP, io.valid, Privilege.UValue)
  io.out.status.set(Status.MPRV, io.valid, Mux(privilege === Privilege.MValue, io.status(Status.MPRV), 0.U(1.W)))
  io.out.privilege.valid := io.valid
  io.out.privilege.bits  := privilege
  io.out.target.valid    := io.valid
  io.out.target.bits     := io.epc
}
class CsrSretEvent(pcWidth: Int) extends Module {
  val io = IO(new CsrXretEventIO(Seq(Status.SPP, Status.SPIE), Status.sret, pcWidth))
  io.out.status.set(Status.SIE, io.valid, io.status(Status.SPIE))
  io.out.status.set(Status.SPIE, io.valid, 1.U(1.W))
  io.out.status.set(Status.SPP, io.valid, 0.U(1.W))
  io.out.status.set(Status.MPRV, io.valid, 0.U(1.W))
  io.out.privilege.valid := io.valid
  io.out.privilege.bits  := Cat(0.U(1.W), io.status(Status.SPP))
  io.out.target.valid    := io.valid
  io.out.target.bits     := io.epc
}

/** No architectural storage; trap payload is already selected and normalized by ROB/TrapHandle. */
class CsrTrapEntryEvent(machine: Boolean, pcWidth: Int) extends Module {
  override def desiredName: String = if (machine) "CsrTrapEntryMEvent" else "CsrTrapEntrySEvent"
  val io                           = IO(new Bundle {
    val valid     = Input(Bool())
    val privilege = Input(UInt(2.W))
    val enabled   = Input(Bool())
    val payload   = Input(new CsrTrapPayload)
    val target    = Input(UInt(pcWidth.W))
    val out       = Output(new CsrTrapEventOutput(if (machine) Status.trapM else Status.trapS, pcWidth))
  })
  if (machine) {
    io.out.status.set(Status.MIE, io.valid, 0.U(1.W))
    io.out.status.set(Status.MPIE, io.valid, io.enabled.asUInt)
    io.out.status.set(Status.MPP, io.valid, io.privilege)
  } else {
    io.out.status.set(Status.SIE, io.valid, 0.U(1.W))
    io.out.status.set(Status.SPIE, io.valid, io.enabled.asUInt)
    io.out.status.set(Status.SPP, io.valid, (io.privilege === Privilege.SValue).asUInt)
  }
  io.out.privilege.valid := io.valid
  io.out.privilege.bits := (if (machine) Privilege.MValue else Privilege.SValue)
  io.out.target.valid   := io.valid
  io.out.target.bits    := io.target
  io.out.payload.valid  := io.valid
  io.out.payload.bits   := io.payload
}
class CsrTrapEntryMEvent(pcWidth: Int)                  extends CsrTrapEntryEvent(true, pcWidth)
class CsrTrapEntrySEvent(pcWidth: Int)                  extends CsrTrapEntryEvent(false, pcWidth)

class CsrEventSet(pcWidth: Int) extends Bundle {
  val status     = new CsrUpdate(Status.all.filter(_.stored))
  val machine    = Valid(new CsrTrapPayload)
  val supervisor = Valid(new CsrTrapPayload)
  val privilege  = Valid(UInt(2.W))
  val target     = Valid(UInt(pcWidth.W))
}
class CsrEventState             extends Bundle {
  val status    = new CsrBundle(Status.all.filter(_.stored))
  val privilege = UInt(2.W)
  val mepc      = UInt(64.W)
  val sepc      = UInt(64.W)
}

/** Combinational event composition; handshake and response holding remain in Csr. */
class CsrEvents(params: BundleParams) extends Module {
  val io    = IO(new Bundle {
    val state       = Input(new CsrEventState)
    val mret        = Input(Bool())
    val sret        = Input(Bool())
    val trap        = Input(Bool())
    val trapToS     = Input(Bool())
    val trapPayload = Input(new CsrTrapPayload)
    val trapTarget  = Input(UInt(params.pcWidth.W))
    val out         = Output(new CsrEventSet(params.pcWidth))
  })
  val mret  = Module(new CsrMretEvent(params.pcWidth))
  val sret  = Module(new CsrSretEvent(params.pcWidth))
  val trapM = Module(new CsrTrapEntryMEvent(params.pcWidth))
  val trapS = Module(new CsrTrapEntrySEvent(params.pcWidth))
  mret.io.valid    := io.mret
  sret.io.valid    := io.sret
  mret.io.status.fields.foreach(f => mret.io.status(f) := io.state.status(f))
  sret.io.status.fields.foreach(f => sret.io.status(f) := io.state.status(f))
  mret.io.epc      := io.state.mepc
  sret.io.epc      := io.state.sepc
  trapM.io.valid   := io.trap && !io.trapToS
  trapS.io.valid   := io.trap && io.trapToS
  for (t <- Seq(trapM, trapS)) {
    t.io.privilege := io.state.privilege
    t.io.payload   := io.trapPayload
    t.io.target    := io.trapTarget
  }
  trapM.io.enabled := io.state.status(Status.MIE).asBool
  trapS.io.enabled := io.state.status(Status.SIE).asBool
  val outputs = Seq(mret.io.out, sret.io.out, trapM.io.out, trapS.io.out)
  assert(PopCount(Seq(io.mret, io.sret, io.trap)) <= 1.U, "architectural CSR events overlap")
  io.out.status.clear()
  for (f <- io.out.status.fields) {
    val sources = outputs.filter(_.status.fields.contains(f)).map(_.status(f))
    if (sources.nonEmpty) {
      io.out.status(f).valid := sources.map(_.valid).reduce(_ || _)
      io.out.status(f).bits  := Mux1H(sources.map(s => s.valid -> s.bits))
    }
  }
  io.out.machine := trapM.io.out.payload
  io.out.supervisor      := trapS.io.out.payload
  io.out.privilege.valid := outputs.map(_.privilege.valid).reduce(_ || _)
  io.out.privilege.bits  := Mux1H(outputs.map(o => o.privilege.valid -> o.privilege.bits))
  io.out.target.valid    := outputs.map(_.target.valid).reduce(_ || _)
  io.out.target.bits     := Mux1H(outputs.map(o => o.target.valid -> o.target.bits))
}
