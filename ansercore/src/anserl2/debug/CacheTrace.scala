/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.debug

import anserl2._
import anserl2.chi.PortIO
import anserl2.debug.chiron.{CHIParameters, CLog, CLogB}
import chisel3._
import chisel3.util._

/** L2-specific probes; event sinks are input-only and never participate in control. */
object CacheTrace {
  class Transfer[T <: Record](gen: T)              extends Bundle {
    val accepted = Bool()
    val message  = gen.cloneType
  }
  def transfer[T <: Record](name: String, port: DecoupledIO[T], clock: Clock, reset: Reset): Unit = {
    val table = ChiselDB.createTable(name, new Transfer(port.bits), basicDB = true)
    val row   = Wire(new Transfer(port.bits))
    row.accepted := port.ready
    row.message  := port.bits
    table.log(row, port.valid, name, clock, reset)
  }
  class PrefetchCycle(p: CacheParams, slices: Int) extends Bundle {
    val trainingDropped        = UInt(slices.W)
    val delayedTrainingDropped = Bool()
    val train                  = Valid(new prefetch.PrefetchTrain(p))
    val issue                  = Valid(new PrefetchReq(p))
    val drop                   = Valid(new PrefetchReq(p))
    val complete               = Valid(new prefetch.PrefetchResponse(p))
  }
  class PhysicalTransfer                           extends Bundle {
    val channel  = UInt(3.W)
    val node     = UInt(11.W)
    val flitBits = UInt(10.W)
    val flit     = UInt(512.W)
  }
  def physical(port: PortIO, d: ChiParams, node: UInt, clock: Clock, reset: Reset): Unit = {
    if (ChiselDB.isEnabled) {
      val table    = ChiselDB.createTable("CHIFlit", new PhysicalTransfer, basicDB = true)
      val channels = Seq(
        (CLog.ChannelTXREQ, port.tx.req.flit, port.tx.req.flitv),
        (CLog.ChannelRXRSP, port.rx.rsp.flit, port.rx.rsp.flitv),
        (CLog.ChannelRXDAT, port.rx.dat.flit, port.rx.dat.flitv),
        (CLog.ChannelRXSNP, port.rx.snp.flit, port.rx.snp.flitv),
        (CLog.ChannelTXRSP, port.tx.rsp.flit, port.tx.rsp.flitv),
        (CLog.ChannelTXDAT, port.tx.dat.flit, port.tx.dat.flitv),
      )
      for ((channel, flit, valid) <- channels) {
        val row = Wire(new PhysicalTransfer)
        row.channel := channel.U; row.node := node; row.flitBits := flit.getWidth.U; row.flit := flit
        table.log(row, valid, s"L2.CHI.$channel", clock, reset)
      }
    }
    // The format and DPI ABI are those of XSCache utility/chiron/CLog.scala.
    // CLog is independent of SQLite and records physical FLITV (not LCRDV).
    if (CLogB.isEnabled) {
      val once = RegNext(!reset.asBool, false.B)
      CLogB.logTopology("anserl2", clock, reset, !once, CLogB.topology)
    }
    CLogB.logParameters(
      "anserl2",
      clock,
      reset,
      true.B,
      new CHIParameters(
        CLog.IssueE,
        d.nodeIdBits,
        d.addrBits,
        4,
        4,
        d.dataBits,
        d.dataCheck.isDefined,
        d.enablePoison,
        true,
      ),
    )
    CLogB.logFlitsRNOfRNF(
      "anserl2",
      false,
      clock,
      reset,
      node,
      port.tx.req.flit,
      port.tx.req.flitv,
      port.rx.rsp.flit,
      port.rx.rsp.flitv,
      port.rx.dat.flit,
      port.rx.dat.flitv,
      port.rx.snp.flit,
      port.rx.snp.flitv,
      port.tx.rsp.flit,
      port.tx.rsp.flitv,
      port.tx.dat.flit,
      port.tx.dat.flitv,
    )
    // The elaboration entry supplies topology explicitly; it is not inferred
    // from a transaction ID or a software model's guess.
  }
}
