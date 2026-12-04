package ansercore.backend.datapath

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

class AnsPcAnchor(val params: BundleParams)                          extends Bundle              {
  val ftqPtr    = new FtqPtr(params)
  val ftqOffset = UInt(params.ftqOffsetWidth.W)
}
class AnsPcAllocation(params: BundleParams)                          extends AnsPcAnchor(params) {
  val base = UInt(params.pcWidth.W)
}
class AnsPcTargetReadPort(val params: BundleParams = BundleParams()) extends Bundle              {
  val valid     = Input(Bool())
  val ftqPtr    = Input(new FtqPtr(params))
  val ftqOffset = Input(UInt(params.ftqOffsetWidth.W))
  val pc        = Output(UInt(params.pcWidth.W))
}

/** A tag/refcount protected FTQ base map. References count ROB groups, not uops. Freeing a row does not permit
  * same-cycle reuse; reads capture before it can be overwritten.
  */
class AnsPcTargetMem(val params: BundleParams = BundleParams(), val numRead: Int, val releasePorts: Int = 128)
    extends Module {
  private val refWidth = params.robIndexWidth
  val io               = IO(new Bundle {
    val probe     = Input(Vec(params.renameWidth, Valid(new AnsPcAllocation(params))))
    val available = Output(Bool())
    val acquire   = Input(Vec(params.renameWidth, Valid(new AnsPcAllocation(params))))
    val release   = Input(Vec(releasePorts, Valid(new FtqPtr(params))))
    val read      = Vec(numRead, new AnsPcTargetReadPort(params))
  })
  val base             = Reg(Vec(params.ftqEntries, UInt(params.pcWidth.W)))
  val tag              = Reg(Vec(params.ftqEntries, Bool()))
  val refs             = RegInit(VecInit(Seq.fill(params.ftqEntries)(0.U(refWidth.W))))
  val valid            = RegInit(VecInit(Seq.fill(params.ftqEntries)(false.B)))
  io.available := io.probe
    .map { p =>
      !p.valid || !valid(p.bits.ftqPtr.value) ||
      (tag(p.bits.ftqPtr.value) === p.bits.ftqPtr.flag && base(p.bits.ftqPtr.value) === p.bits.base)
    }
    .reduce(_ && _)
  for {
    i <- 0 until params.renameWidth
    j <- 0 until i
  } {
    when(io.probe(i).valid && io.probe(j).valid && io.probe(i).bits.ftqPtr.value === io.probe(j).bits.ftqPtr.value) {
      assert(
        io.probe(i).bits.ftqPtr === io.probe(j).bits.ftqPtr && io.probe(i).bits.base === io.probe(j).bits.base,
        "one dispatch batch assigns conflicting FTQ bases",
      )
    }
  }
  for (row <- 0 until params.ftqEntries) {
    val adds = io.acquire.map(a => a.valid && a.bits.ftqPtr.value === row.U)
    val subs = io.release.map(r => r.valid && r.bits.value === row.U)
    val inc  = PopCount(adds)
    val dec  = PopCount(subs)
    val next = refs(row) +& inc - dec
    when(inc.orR || dec.orR) {
      assert(dec <= refs(row), "FTQ reference underflow")
      assert(next <= (1 << (params.robIndexWidth - 1)).U, "FTQ reference overflow")
      refs(row)  := next
      valid(row) := next =/= 0.U
    }
    when(inc.orR) {
      val a = PriorityMux(adds.zip(io.acquire.map(_.bits)))
      when(valid(row))(assert(tag(row) === a.ftqPtr.flag && base(row) === a.base, "live FTQ base overwritten"))
      base(row) := a.base
      tag(row)  := a.ftqPtr.flag
    }
    io.release.zip(subs).foreach { case (r, hit) =>
      when(hit)(assert(valid(row) && tag(row) === r.bits.flag, "stale FTQ release"))
    }
  }
  io.read.foreach { r =>
    val row = r.ftqPtr.value
    when(r.valid)(assert(valid(row) && tag(row) === r.ftqPtr.flag, "PC query has no live FTQ owner"))
    r.pc := RegEnable(base(row) + (r.ftqOffset << 1), r.valid)
  }
}
