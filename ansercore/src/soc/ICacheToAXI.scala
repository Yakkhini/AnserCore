// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.soc

import chisel3._
import chisel3.util._
import ansercore.AnserModule
import ansercore.frontend.ifu.icache.ICacheL2IO
import ansercore.soc.axi.{AXI4, AXI4MasterIO, AXI4Params}

class ICacheToAXI(bus: AXI4Params) extends AnserModule {
  require(bus.addrBits >= paddrWidth && bus.dataBits == ICacheToL2DataWidth)
  val io = IO(new Bundle {
    val icache = Flipped(new ICacheL2IO)
    val axi    = new AXI4MasterIO(bus)
  })

  // Hold the accepted MSHR across redirects and AXI stalls. The ICache drains
  // discarded refills through RLAST before reusing their IDs.
  val idle :: address :: data :: Nil = Enum(3)
  val state                          = RegInit(idle)
  val req                            = io.icache.req
  val resp                           = io.icache.resp
  val line                           = RegEnable(req.bits, req.fire)
  req.ready := state === idle
  when(req.fire)(state := address)

  val ar = io.axi.ar
  ar.valid      := state === address
  ar.bits.addr  := line.addr << ICacheToL2AddrOffsetWidth
  ar.bits.id    := 0.U
  ar.bits.len   := (ICacheToL2BeatsPerLine - 1).U
  ar.bits.size  := ICacheToL2AddrOffsetWidth.U
  ar.bits.burst := AXI4.burstIncr
  when(ar.fire)(state := data)

  val r = io.axi.r
  r.ready        := state === data && resp.ready
  resp.valid     := state === data && r.valid
  resp.bits.id   := line.id
  resp.bits.data := r.bits.data
  resp.bits.last := r.bits.last
  when(r.fire) {
    assert(r.bits.resp === AXI4.respOkay, "ICache refill outside AXI RAM")
    when(r.bits.last)(state := idle)
  }

  io.axi.aw.valid := false.B
  io.axi.aw.bits  := 0.U.asTypeOf(io.axi.aw.bits)
  io.axi.w.valid  := false.B
  io.axi.w.bits   := 0.U.asTypeOf(io.axi.w.bits)
  io.axi.b.ready  := true.B
}
