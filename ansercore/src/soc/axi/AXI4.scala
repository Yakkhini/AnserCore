// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.soc.axi

import chisel3._
import chisel3.util._

// AXI4 fields used by the SoC interconnect and simulation RAM.
case class AXI4Params(
  addrBits: Int,
  dataBits: Int,
  idBits:   Int,
) {
  require(addrBits > 0, "AXI4 address width must be positive")
  require(dataBits > 0 && dataBits % 8 == 0, "AXI4 data width must be a positive multiple of 8")
  require(idBits > 0, "AXI4 id width must be positive")

  def beatBytes: Int = dataBits / 8
}

class AXI4BundleA(params: AXI4Params) extends Bundle {
  val id    = UInt(params.idBits.W)
  val addr  = UInt(params.addrBits.W)
  val len   = UInt(8.W)
  val size  = UInt(3.W)
  val burst = UInt(2.W)
}

class AXI4BundleW(params: AXI4Params) extends Bundle {
  val data = UInt(params.dataBits.W)
  val strb = UInt(params.beatBytes.W)
  val last = Bool()
}

class AXI4BundleB(params: AXI4Params) extends Bundle {
  val id   = UInt(params.idBits.W)
  val resp = UInt(2.W)
}

class AXI4BundleR(params: AXI4Params) extends Bundle {
  val id   = UInt(params.idBits.W)
  val data = UInt(params.dataBits.W)
  val resp = UInt(2.W)
  val last = Bool()
}

class AXI4SlaveIO(params: AXI4Params) extends Bundle {
  val aw = Flipped(Decoupled(new AXI4BundleA(params)))
  val w  = Flipped(Decoupled(new AXI4BundleW(params)))
  val b  = Decoupled(new AXI4BundleB(params))
  val ar = Flipped(Decoupled(new AXI4BundleA(params)))
  val r  = Decoupled(new AXI4BundleR(params))
}

// Master drives AR/AW/W and receives R/B. Direction is the flip of AXI4SlaveIO, so the two connect with <>.
class AXI4MasterIO(params: AXI4Params) extends Bundle {
  val aw = Decoupled(new AXI4BundleA(params))
  val w  = Decoupled(new AXI4BundleW(params))
  val b  = Flipped(Decoupled(new AXI4BundleB(params)))
  val ar = Decoupled(new AXI4BundleA(params))
  val r  = Flipped(Decoupled(new AXI4BundleR(params)))
}

object AXI4 {
  val respOkay   = 0.U(2.W)
  val respDecerr = 3.U(2.W)
  val burstIncr  = 1.U(2.W)
}
