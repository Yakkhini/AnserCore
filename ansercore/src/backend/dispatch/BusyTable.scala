// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Physical-register readiness tracking (design section 5.1). Allocation marks busy; actual WB clears dependencies;
 * IQ wakeup stores dependencies aged for the next cycle. data0Cancel filters same-cycle zero-latency wakeups; load
 * cancellation revokes readiness. Reset marks all registers ready; integer zero stays ready without dependencies.
 */
package ansercore.backend.dispatch

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueUtils

class BusyTable(
  val params:          BundleParams     = BundleParams(),
  val numReadPorts:    Int,
  val numEntries:      Int,
  val nWb:             Int,
  val nWakeUp:         Int,
  val nAlloc:          Int,
  val nCancel:         Int,
  val isInt:           Boolean,
  val wakeupLoadLanes: Seq[Option[Int]] = Seq.empty,
) extends Module {
  require(numReadPorts > 0 && numEntries > 0, "BusyTable needs ports and entries")
  require(nAlloc > 0 && nCancel > 0, "BusyTable needs allocation and cancel ports")

  require(wakeupLoadLanes.isEmpty || wakeupLoadLanes.size == nWakeUp)
  val loadLanes = if (wakeupLoadLanes.isEmpty) Seq.fill(nWakeUp)(None) else wakeupLoadLanes
  val addrWidth = params.physicalRegWidth

  val busy  = true.B
  val ready = false.B

  val io = IO(new Bundle {
    val read       = Vec(
      numReadPorts,
      new Bundle {
        val req            = Input(UInt(addrWidth.W))
        val busy           = Output(Bool())
        val loadDependency = Output(Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W)))
      },
    )
    val allocPregs = Input(Vec(nAlloc, Valid(UInt(addrWidth.W))))
    val wbPregs    = Input(Vec(nWb, Valid(UInt(addrWidth.W))))
    val wakeUp     = Input(Vec(nWakeUp, Valid(new IQWakeUpBundle(params))))
    val ldCancel   = Input(Vec(params.loadPipelineWidth, new LoadCancel))
    val cancel     = Input(Vec(nCancel, new CancelSignal(params)))
  })

  def toMask(ports: Vec[Valid[UInt]]): UInt =
    VecInit(ports.map(p => Mux(p.valid, UIntToOH(p.bits, numEntries), 0.U(numEntries.W)))).reduce(_ | _)

  val allocMask = toMask(io.allocPregs)
  val wbMask    = toMask(io.wbPregs)

  val table                            = RegInit(VecInit(Seq.fill(numEntries)(ready)))
  val dependencies                     = RegInit(
    VecInit(Seq.fill(numEntries)(0.U.asTypeOf(Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W)))))
  )
  // Decode the destination independently of cancellation. A zero-latency
  // failure revokes only a matching destination in the same register domain.
  private def decode(addr: UInt): UInt = {
    val lowBits = math.min(4, addrWidth)
    val low     = UIntToOH(addr(lowBits - 1, 0))
    val high    = UIntToOH(addr >> lowBits)
    VecInit((0 until numEntries).map(i => high(i >> lowBits) && low(i & ((1 << lowBits) - 1)))).asUInt
  }
  val cancelMask                       = io.cancel
    .map { c =>
      Mux(if (isInt) c.intWen else c.fpWen, decode(c.pdest), 0.U)
    }
    .reduce(_ | _)
  val wakeMasks                        = io.wakeUp.map { w =>
    val wen   = if (isInt) w.bits.rfWen else w.bits.fpWen
    val valid = w.valid && wen && !LoadShouldCancel(w.bits.loadDependency, io.ldCancel)
    val dest  = Mux(valid, decode(w.bits.pdest), 0.U)
    (dest, w.bits.is0Lat)
  }
  val nextWakeDependencies             = io.wakeUp.zip(loadLanes).map { case (w, lane) =>
    IssueUtils.wakeupDependency(w.bits.loadDependency, lane)
  }
  for (idx <- 0 until numEntries) {
    // A same-address Data0 cancellation can only suppress zero-latency
    // producers. Prepare both priority results before that signal arrives.
    def update(skipZero: Boolean): (Bool, Vec[UInt]) = {
      val hits      = wakeMasks.map { case (dest, zero) => dest(idx) && !(skipZero.B && zero) }
      val hit       = hits.foldLeft(false.B)(_ || _)
      val oldDep    = dependencies(idx)
      val chosen    = if (hits.isEmpty) oldDep else Mux1H(PriorityEncoderOH(VecInit(hits).asUInt), nextWakeDependencies)
      val stillBusy = !hit && (table(idx) || LoadShouldCancel(oldDep, io.ldCancel))
      (stillBusy, Mux(hit, chosen, IssueUtils.shiftLoadDependency(oldDep)))
    }
    val (normalBusy, normalDep)                      = update(false)
    val (retryBusy, retryDep)                        = update(true)
    table(idx)        := allocMask(idx) || (!wbMask(idx) && Mux(cancelMask(idx), retryBusy, normalBusy))
    dependencies(idx) := Mux(
      allocMask(idx) || wbMask(idx),
      0.U.asTypeOf(normalDep),
      Mux(cancelMask(idx), retryDep, normalDep),
    )
  }
  if (isInt) {
    table(0)        := ready
    dependencies(0) := 0.U.asTypeOf(dependencies(0))
  }
  for (port <- io.read) {
    val zero      = if (isInt) port.req === 0.U else false.B
    val allocated = io.allocPregs.map(a => a.valid && a.bits === port.req).reduce(_ || _)
    val cancelled = LoadShouldCancel(dependencies(port.req), io.ldCancel)
    port.busy           := !zero && (table(port.req) || allocated || cancelled)
    port.loadDependency := Mux(zero || allocated, 0.U.asTypeOf(dependencies(0)), dependencies(port.req))
  }
}
