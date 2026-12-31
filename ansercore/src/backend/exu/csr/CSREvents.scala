// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams
import CSRLayouts.Status

/** Combinational values for EPC/cause/tval updates; the destination CSRs own the storage. */
class CSRTrapPayload                                             extends Bundle                          {
  val epc   = UInt(64.W)
  val cause = UInt(64.W)
  val tval  = UInt(64.W)
}
class CSREventOutput(fields: Seq[CSRFieldDef], pcWidth: Int)     extends Bundle                          {
  val status    = new CSRUpdate(fields)
  val privilege = Valid(UInt(2.W))
  val target    = Valid(UInt(pcWidth.W))
}
class CSRTrapEventOutput(fields: Seq[CSRFieldDef], pcWidth: Int) extends CSREventOutput(fields, pcWidth) {
  val payload = Valid(new CSRTrapPayload)
}

/** Shared xRET port shape with separate old-state and updated-field sets. */
class CSRXRETEventIO(
  inputFields:  Seq[CSRFieldDef],
  outputFields: Seq[CSRFieldDef],
  pcWidth:      Int,
) extends Bundle {
  val valid  = Input(Bool())
  val status = Input(new CSRBundle(inputFields))
  val epc    = Input(UInt(64.W))
  val out    = Output(new CSREventOutput(outputFields, pcWidth))
}

/** RISC-V ISA 20260917 #otherpriv; event valid means accepted, not merely decoded. */
class CSRMRETEvent(pcWidth: Int) extends Module {
  val io        = IO(new CSRXRETEventIO(Seq(Status.MPP, Status.MPIE, Status.MPRV), Status.mret, pcWidth))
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
class CSRSRETEvent(pcWidth: Int) extends Module {
  val io = IO(new CSRXRETEventIO(Seq(Status.SPP, Status.SPIE), Status.sret, pcWidth))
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
class CSRTrapEntryEvent(machine: Boolean, pcWidth: Int) extends Module {
  override def desiredName: String = if (machine) "CSRTrapEntryMEvent" else "CSRTrapEntrySEvent"
  val io                           = IO(new Bundle {
    val valid     = Input(Bool())
    val privilege = Input(UInt(2.W))
    val enabled   = Input(Bool())
    val payload   = Input(new CSRTrapPayload)
    val target    = Input(UInt(pcWidth.W))
    val out       = Output(new CSRTrapEventOutput(if (machine) Status.trapM else Status.trapS, pcWidth))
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
class CSRTrapEntryMEvent(pcWidth: Int)                  extends CSRTrapEntryEvent(true, pcWidth)
class CSRTrapEntrySEvent(pcWidth: Int)                  extends CSRTrapEntryEvent(false, pcWidth)

class CSREventSet(pcWidth: Int) extends Bundle {
  val status     = new CSRUpdate(Status.all.filter(_.stored))
  val machine    = Valid(new CSRTrapPayload)
  val supervisor = Valid(new CSRTrapPayload)
  val privilege  = Valid(UInt(2.W))
  val target     = Valid(UInt(pcWidth.W))
}
class CSREventState             extends Bundle {
  val status    = new CSRBundle(Status.all.filter(_.stored))
  val privilege = UInt(2.W)
  val mepc      = UInt(64.W)
  val sepc      = UInt(64.W)
}

/** Combinational event composition; handshake and response holding remain in CSR. */
class CSREvents(params: BundleParams) extends Module {
  val io    = IO(new Bundle {
    val state       = Input(new CSREventState)
    val mret        = Input(Bool())
    val sret        = Input(Bool())
    val trap        = Input(Bool())
    val trapToS     = Input(Bool())
    val trapPayload = Input(new CSRTrapPayload)
    val trapTarget  = Input(UInt(params.pcWidth.W))
    val out         = Output(new CSREventSet(params.pcWidth))
  })
  val mret  = Module(new CSRMRETEvent(params.pcWidth))
  val sret  = Module(new CSRSRETEvent(params.pcWidth))
  val trapM = Module(new CSRTrapEntryMEvent(params.pcWidth))
  val trapS = Module(new CSRTrapEntrySEvent(params.pcWidth))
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
