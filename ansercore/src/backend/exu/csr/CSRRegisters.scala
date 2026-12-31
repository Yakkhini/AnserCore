// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams

class CSRAccessResult extends Bundle {
  val known            = Bool()
  val read             = UInt(64.W)
  val rmw              = UInt(64.W)
  val minimumPrivilege = UInt(2.W)
  val readOnly         = Bool()
  val refetch          = Bool()
}

/** Composition and bindings only. Every architectural register has one independent owner. */
class CSRRegisters(params: BundleParams = BundleParams(), config: CSRParams = CSRParams()) extends Module {
  val io                                                            = IO(new Bundle {
    val address        = Input(UInt(12.W))
    val access         = Output(new CSRAccessResult)
    val write          = Input(Valid(new CSRWrite))
    val events         = Input(new CSREventSet(params.pcWidth))
    val privilege      = Input(UInt(2.W))
    val retired        = Input(UInt(params.uop.retiredWidth(params.commitWidth).W))
    val fflags         = Input(Valid(UInt(5.W)))
    val dirtyFS        = Input(Bool())
    val pending        = Input(UInt(64.W))
    val time           = Input(UInt(64.W))
    val hartID         = Input(UInt(64.W))
    val state          = Output(new CSRState)
    val mmuContext     = Output(new CSRMMUContext)
    val eventState     = Output(new CSREventState)
    val trapState      = Output(new CSRTrapState)
    val permitState    = Output(new CSRPermitState)
    val pendingState   = Output(new CSRPendingState)
    val interruptState = Output(new CSRInterruptState)
  })
  import CSRAddress._
  import CSRLayouts.{Counter, Interrupt, Status}
  val modules: Map[Int, CSRRegister]                                = CSRCatalog.owners.map { d =>
    val m: CSRRegister = d.address match {
      case `mstatus`  => Module(new CSRMstatus)
      case `fcsr`     => Module(new CSRFCSR)
      case `mcycle`   => Module(new CSRCounter(d, params, false))
      case `minstret` => Module(new CSRCounter(d, params, true))
      case _          => Module(new CSRRegister(d))
    }
    m.io.write := 0.U.asTypeOf(m.io.write)
    m.io.event.clear()
    d.address -> m
  }.toMap
  def raw(a: Int): UInt                                             = modules(a).io.raw
  def pmpConfigByte(index: Int): UInt                               = {
    require(index >= 0 && index < 16)
    if (index < 8) raw(pmpcfg0)(index * 8 + 7, index * 8)
    else raw(pmpcfg2)((index - 8) * 8 + 7, (index - 8) * 8)
  }
  def pmpAddressLocked(index: Int): Bool                            = {
    val ownLocked = pmpConfigByte(index)(7)
    if (index == 15) ownLocked
    else {
      val next = pmpConfigByte(index + 1)
      ownLocked || (next(7) && next(4, 3) === 1.U)
    }
  }
  def pmpConfigWriteMask(base: Int): UInt                           = Cat((7 to 0 by -1).map { slot =>
    val config = pmpConfigByte(base + slot)
    Mux(config(7), 0.U(8.W), "h9f".U(8.W))
  })
  val status                                                        = modules(mstatus).io.value
  modules(mstatus).asInstanceOf[CSRMstatus].dirty := io.dirtyFS || io.fflags.valid ||
    (io.write.valid && Seq(fcsr, fflags, frm).map(a => io.write.bits.addr === a.U).reduce(_ || _))
  modules(fcsr).asInstanceOf[CSRFCSR].fflags := io.fflags
  for (a <- Seq(mcycle, minstret)) {
    val c = modules(a).asInstanceOf[CSRCounter]
    c.control.retired := io.retired
    c.control.inhibit := modules(mcountinhibit).io.value(if (a == mcycle) Counter.CY else Counter.IR).asBool
  }
  modules(mstatus).io.event.connectFrom(io.events.status)
  for (
    (update, addresses) <-
      Seq(io.events.machine -> Seq(mepc, mcause, mtval), io.events.supervisor -> Seq(sepc, scause, stval))
  ) {
    for ((a, data) <- addresses.zip(Seq(update.bits.epc, update.bits.cause, update.bits.tval))) {
      val m = modules(a)
      m.storedFields.foreach(f => m.io.event.set(f, update.valid, f.extract(data)))
    }
  }
  def ownerRead(a: Int): UInt                                       = a match {
    case `misa`    => config.misa.U(64.W)
    case `mip`     => io.pending
    case `time`    => io.time
    case `mhartid` => io.hartID
    case _         => modules(a).io.read
  }
  def writeOwner(a: Int, valid: Bool, data: UInt, mask: UInt): Unit = {
    when(valid) {
      modules(a).io.write.valid := true.B
      modules(a).io.write.data  := data
      modules(a).io.write.mask  := mask
    }
  }
  val ownerBindings                                                 = CSRCatalog.owners.map { d =>
    val read = ownerRead(d.address)
    val mask = d.address match {
      case `mip`                                   =>
        Mux(
          modules(menvcfg).io.value(CSRLayouts.STCE).asBool,
          (d.writableMask & ~Interrupt.STIP.mask).U(64.W),
          d.writableMask.U(64.W),
        )
      case `pmpcfg0`                               => pmpConfigWriteMask(0)
      case `pmpcfg2`                               => pmpConfigWriteMask(8)
      case a if a >= pmpaddr0 && a < pmpaddr0 + 16 =>
        Mux(pmpAddressLocked(a - pmpaddr0), 0.U(64.W), d.writableMask.U(64.W))
      case _                                       => d.writableMask.U(64.W)
    }
    CSRBinding(
      d,
      read,
      if (d.address == mip) raw(mip) else read,
      (v: Bool, data: UInt) => writeOwner(d.address, v, data, mask),
    )
  }
  val aliasBindings                                                 = CSRCatalog.aliases.map { d =>
    val a         = d.alias.get
    val owner     = CSRCatalog.required(a.owner)
    val source    = ownerRead(a.owner)
    val visible   = CSRLayout.pack(d.fields)(f => owner.fields.find(_.name == f.name).get.extract(source))
    val delegated = d.address == sie || d.address == sip
    val read      = if (delegated) visible & raw(mideleg) else visible
    val rmw       = if (d.address == sip) raw(mip) & raw(mideleg) else read
    val writable  = d.fields.filter(f => a.writableFields.contains(f.name))
    CSRBinding(
      d,
      read,
      rmw,
      (v: Bool, data: UInt) => {
        val translated = CSRLayout.pack(writable.map(f => owner.fields.find(_.name == f.name).get)) { field =>
          d.fields.find(_.name == field.name).get.extract(data)
        }
        val mask       = CSRLayout.mask(writable.map(f => owner.fields.find(_.name == f.name).get)).U(64.W)
        writeOwner(a.owner, v, translated, if (delegated) mask & raw(mideleg) else mask)
      },
    )
  }
  val csrRWMap                                                      = (ownerBindings ++ aliasBindings).sortBy(_.definition.address)
  require(csrRWMap.map(_.definition) == CSRCatalog.definitions, "CSR binding/catalog mismatch")
  val readHits                                                      = csrRWMap.map(b => io.address === b.definition.address.U(12.W))
  io.access.known := readHits.reduce(_ || _)
  io.access.read := Mux1H(readHits.zip(csrRWMap.map(_.read)))
  io.access.rmw := Mux1H(readHits.zip(csrRWMap.map(_.rmw)))
  io.access.minimumPrivilege := Mux1H(readHits.zip(csrRWMap.map(_.definition.minimumPrivilege.U(2.W))))
  io.access.readOnly := Mux1H(readHits.zip(csrRWMap.map(_.definition.readOnly.B)))
  io.access.refetch := Mux1H(readHits.zip(csrRWMap.map(_.definition.requiresRefetchOnWrite.B)))
  csrRWMap.foreach(b => b.write(io.write.valid && io.write.bits.addr === b.definition.address.U, io.write.bits.data))
  when(io.write.valid)(assert(csrRWMap.map(b => io.write.bits.addr === b.definition.address.U).reduce(_ || _)))

  io.state.privilege                                := io.privilege
  // Compatibility/debug view: stored bits only, no new state and no alias copies.
  for {
    group        <- Seq(io.state.machine, io.state.supervisor, io.state.unprivileged)
    (name, sink) <- group.elements
  } {
    sink := raw(CSRCatalog.owners.find(_.name == name).get.address)
  }
  io.mmuContext.satp                                := raw(satp)
  io.mmuContext.privilege                           := io.privilege
  io.mmuContext.mstatus                             := raw(mstatus)
  io.mmuContext.pmpConfig(0)                        := raw(pmpcfg0)
  io.mmuContext.pmpConfig(1)                        := raw(pmpcfg2)
  for (i <- 0 until 16) io.mmuContext.pmpAddress(i) := raw(pmpaddr0 + i)
  io.eventState.status                              := status
  io.eventState.privilege                           := io.privilege
  io.eventState.mepc                                := raw(mepc)
  io.eventState.sepc                                := raw(sepc)
  io.trapState.privilege                            := io.privilege
  io.trapState.medeleg                              := raw(medeleg)
  io.trapState.mtvec                                := raw(mtvec)
  io.trapState.stvec                                := raw(stvec)
  io.permitState.privilege                          := io.privilege
  io.permitState.fs                                 := status(Status.FS)
  io.permitState.frm                                := modules(fcsr).io.value(CSRLayouts.FCSR.FRM)
  io.permitState.tsr                                := status(Status.TSR).asBool
  io.permitState.tw                                 := status(Status.TW).asBool
  io.permitState.tvm                                := status(Status.TVM).asBool
  io.permitState.mcounteren                         := raw(mcounteren)(2, 0)
  io.permitState.scounteren                         := raw(scounteren)(2, 0)
  io.permitState.stce                               := modules(menvcfg).io.value(CSRLayouts.STCE).asBool
  io.pendingState.software                          := raw(mip)
  io.pendingState.stimecmp                          := raw(stimecmp)
  io.pendingState.stce                              := modules(menvcfg).io.value(CSRLayouts.STCE).asBool
  io.interruptState.privilege                       := io.privilege
  io.interruptState.mie                             := raw(mie)
  io.interruptState.mideleg                         := raw(mideleg)
  io.interruptState.machineEnabled                  := status(Status.MIE).asBool
  io.interruptState.supervisorEnabled               := status(Status.SIE).asBool
}
