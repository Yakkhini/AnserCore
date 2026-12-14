// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu

import chisel3._
import chisel3.util._
import ansercore.frontend.FTQToIFUIO
import ansercore.frontend.IFUToFTQIO
import ansercore.frontend.ifu.icache.{ICache, ICacheL2IO}
import ansercore.frontend.ifu.ibuffer.{IBuffer, InstPacket}
import ansercore.frontend.ifu.wayLookupQueue.WayLookupQueue
import ansercore.FrontendMMUIO

class IFU extends IFUModule {
  class IFUIO extends IFUBundle {
    val flush     = Input(Bool())
    val fencei    = Input(Bool())
    val fromFTQ   = Flipped(new FTQToIFUIO)
    val toFTQ     = new IFUToFTQIO
    val toBackend = Vec(DecodeWidth, Decoupled(new InstPacket))
    val mmu       = new FrontendMMUIO
    val l2        = new ICacheL2IO
  }
  val io: IFUIO = IO(new IFUIO)
  val lookupPipe = Module(new LookupPipe)
  val fetchPipe  = Module(new FetchPipe)
  val wayLookup  = Module(new WayLookupQueue)
  val icache     = Module(new ICache)
  val ibuffer    = Module(new IBuffer)

  val predecodeRedirect = fetchPipe.io.toFTQ.predecodeUpdate.valid &&
    fetchPipe.io.toFTQ.predecodeUpdate.bits.preDecodeInfo.redirectValid

  lookupPipe.io.lookup      <> io.fromFTQ.lookup
  lookupPipe.io.bpuOverride <> io.fromFTQ.bpuOverride
  lookupPipe.io.flush       := io.flush || predecodeRedirect
  io.mmu                    <> lookupPipe.io.mmu
  lookupPipe.io.cache       <> icache.io.lookup

  wayLookup.io.lookupPush <> lookupPipe.io.wayLookup
  wayLookup.io.probe      <> lookupPipe.io.wayLookupProbe
  wayLookup.io.flush      := io.flush || predecodeRedirect

  fetchPipe.io.fetch              <> io.fromFTQ.fetch
  fetchPipe.io.bpuOverride        <> io.fromFTQ.bpuOverride
  fetchPipe.io.predecodeQueryResp := io.fromFTQ.predecodeQueryResp
  fetchPipe.io.wayLookup          <> wayLookup.io.fetchPop
  fetchPipe.io.icache             <> icache.io.fetch
  fetchPipe.io.flush              := io.flush
  io.toFTQ                        <> fetchPipe.io.toFTQ
  ibuffer.io.enq                  <> fetchPipe.io.toIBuffer

  icache.io.flush  := io.flush || predecodeRedirect
  icache.io.fencei := io.fencei
  io.l2            <> icache.io.l2

  ibuffer.io.flush := io.flush
  io.toBackend.zip(ibuffer.io.deq).foreach { case (out, deq) =>
    out.valid := deq.valid
    out.bits  := deq.bits
    deq.ready := out.ready
  }
}
