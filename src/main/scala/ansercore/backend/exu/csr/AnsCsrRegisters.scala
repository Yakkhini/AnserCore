package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams

class AnsCsrAccessResult extends Bundle {
  val known            = Bool()
  val read             = UInt(64.W)
  val rmw              = UInt(64.W)
  val minimumPrivilege = UInt(2.W)
  val readOnly         = Bool()
  val refetch          = Bool()
}

/** Composition and bindings only. Every architectural register has one independent owner. */
class AnsCsrRegisters(params: BundleParams = BundleParams(), config: AnsCsrParams = AnsCsrParams()) extends Module {
  val io                                                            = IO(new Bundle {
    val address        = Input(UInt(12.W))
    val access         = Output(new AnsCsrAccessResult)
    val write          = Input(Valid(new AnsCsrWrite))
    val events         = Input(new AnsCsrEventSet(params.pcWidth))
    val privilege      = Input(UInt(2.W))
    val retired        = Input(UInt(params.uop.retiredWidth(params.commitWidth).W))
    val fflags         = Input(Valid(UInt(5.W)))
    val dirtyFs        = Input(Bool())
    val pending        = Input(UInt(64.W))
    val time           = Input(UInt(64.W))
    val hartId         = Input(UInt(64.W))
    val state          = Output(new AnsCsrState)
    val eventState     = Output(new AnsCsrEventState)
    val trapState      = Output(new AnsCsrTrapState)
    val permitState    = Output(new AnsCsrPermitState)
    val pendingState   = Output(new AnsCsrPendingState)
    val interruptState = Output(new AnsCsrInterruptState)
  })
  import AnsCsrAddress._
  import AnsCsrLayouts.{Counter, Interrupt, Status}
  val modules: Map[Int, AnsCsrRegister]                             = AnsCsrCatalog.owners.map { d =>
    val m: AnsCsrRegister = d.address match {
      case `mstatus`  => Module(new AnsCsrMstatus)
      case `fcsr`     => Module(new AnsCsrFcsr)
      case `mcycle`   => Module(new AnsCsrCounter(d, params, false))
      case `minstret` => Module(new AnsCsrCounter(d, params, true))
      case _          => Module(new AnsCsrRegister(d))
    }
    m.io.write := 0.U.asTypeOf(m.io.write)
    m.io.event.clear()
    d.address -> m
  }.toMap
  def raw(a: Int): UInt                                             = modules(a).io.raw
  val status                                                        = modules(mstatus).io.value
  modules(mstatus).asInstanceOf[AnsCsrMstatus].dirty := io.dirtyFs || io.fflags.valid ||
    (io.write.valid && Seq(fcsr, fflags, frm).map(a => io.write.bits.addr === a.U).reduce(_ || _))
  modules(fcsr).asInstanceOf[AnsCsrFcsr].fflags := io.fflags
  for (a <- Seq(mcycle, minstret)) {
    val c = modules(a).asInstanceOf[AnsCsrCounter]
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
    case `mhartid` => io.hartId
    case _         => modules(a).io.read
  }
  def writeOwner(a: Int, valid: Bool, data: UInt, mask: UInt): Unit = {
    when(valid) {
      modules(a).io.write.valid := true.B
      modules(a).io.write.data  := data
      modules(a).io.write.mask  := mask
    }
  }
  val ownerBindings                                                 = AnsCsrCatalog.owners.map { d =>
    val read = ownerRead(d.address)
    val mask =
      if (d.address == mip)
        Mux(
          modules(menvcfg).io.value(AnsCsrLayouts.STCE).asBool,
          (d.writableMask & ~Interrupt.STIP.mask).U(64.W),
          d.writableMask.U(64.W),
        )
      else d.writableMask.U(64.W)
    AnsCsrBinding(
      d,
      read,
      if (d.address == mip) raw(mip) else read,
      (v: Bool, data: UInt) => writeOwner(d.address, v, data, mask),
    )
  }
  val aliasBindings                                                 = AnsCsrCatalog.aliases.map { d =>
    val a         = d.alias.get
    val owner     = AnsCsrCatalog.required(a.owner)
    val source    = ownerRead(a.owner)
    val visible   = AnsCsrLayout.pack(d.fields)(f => owner.fields.find(_.name == f.name).get.extract(source))
    val delegated = d.address == sie || d.address == sip
    val read      = if (delegated) visible & raw(mideleg) else visible
    val rmw       = if (d.address == sip) raw(mip) & raw(mideleg) else read
    val writable  = d.fields.filter(f => a.writableFields.contains(f.name))
    AnsCsrBinding(
      d,
      read,
      rmw,
      (v: Bool, data: UInt) => {
        val translated = AnsCsrLayout.pack(writable.map(f => owner.fields.find(_.name == f.name).get)) { field =>
          d.fields.find(_.name == field.name).get.extract(data)
        }
        val mask       = AnsCsrLayout.mask(writable.map(f => owner.fields.find(_.name == f.name).get)).U(64.W)
        writeOwner(a.owner, v, translated, if (delegated) mask & raw(mideleg) else mask)
      },
    )
  }
  val csrRwMap                                                      = (ownerBindings ++ aliasBindings).sortBy(_.definition.address)
  require(csrRwMap.map(_.definition) == AnsCsrCatalog.definitions, "CSR binding/catalog mismatch")
  val readHits                                                      = csrRwMap.map(b => io.address === b.definition.address.U(12.W))
  io.access.known := readHits.reduce(_ || _)
  io.access.read := Mux1H(readHits.zip(csrRwMap.map(_.read)))
  io.access.rmw := Mux1H(readHits.zip(csrRwMap.map(_.rmw)))
  io.access.minimumPrivilege := Mux1H(readHits.zip(csrRwMap.map(_.definition.minimumPrivilege.U(2.W))))
  io.access.readOnly := Mux1H(readHits.zip(csrRwMap.map(_.definition.readOnly.B)))
  io.access.refetch := Mux1H(readHits.zip(csrRwMap.map(_.definition.requiresRefetchOnWrite.B)))
  csrRwMap.foreach(b => b.write(io.write.valid && io.write.bits.addr === b.definition.address.U, io.write.bits.data))
  when(io.write.valid)(assert(csrRwMap.map(b => io.write.bits.addr === b.definition.address.U).reduce(_ || _)))

  io.state.privilege                  := io.privilege
  // Compatibility/debug view: stored bits only, no new state and no alias copies.
  for {
    group        <- Seq(io.state.machine, io.state.supervisor, io.state.unprivileged)
    (name, sink) <- group.elements
  } {
    sink := raw(AnsCsrCatalog.owners.find(_.name == name).get.address)
  }
  io.eventState.status                := status
  io.eventState.privilege             := io.privilege
  io.eventState.mepc                  := raw(mepc)
  io.eventState.sepc                  := raw(sepc)
  io.trapState.privilege              := io.privilege
  io.trapState.medeleg                := raw(medeleg)
  io.trapState.mtvec                  := raw(mtvec)
  io.trapState.stvec                  := raw(stvec)
  io.permitState.privilege            := io.privilege
  io.permitState.fs                   := status(Status.FS)
  io.permitState.frm                  := modules(fcsr).io.value(AnsCsrLayouts.Fcsr.FRM)
  io.permitState.tsr                  := status(Status.TSR).asBool
  io.permitState.tw                   := status(Status.TW).asBool
  io.permitState.tvm                  := status(Status.TVM).asBool
  io.permitState.mcounteren           := raw(mcounteren)(2, 0)
  io.permitState.scounteren           := raw(scounteren)(2, 0)
  io.permitState.stce                 := modules(menvcfg).io.value(AnsCsrLayouts.STCE).asBool
  io.pendingState.software            := raw(mip)
  io.pendingState.stimecmp            := raw(stimecmp)
  io.pendingState.stce                := modules(menvcfg).io.value(AnsCsrLayouts.STCE).asBool
  io.interruptState.privilege         := io.privilege
  io.interruptState.mie               := raw(mie)
  io.interruptState.mideleg           := raw(mideleg)
  io.interruptState.machineEnabled    := status(Status.MIE).asBool
  io.interruptState.supervisorEnabled := status(Status.SIE).asBool
}
