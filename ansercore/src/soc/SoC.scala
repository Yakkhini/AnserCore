// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.soc

import chisel3._
import ansercore.{AnserModule, Kconfig}
import ansercore.sim.HybridCore
import ansercore.soc.axi.{AXI4AddrSet, AXI4Memory, AXI4Params, AXI4Xbar}

class SoC extends AnserModule {
  val ramBase = Kconfig.ramBase
  val axi     = AXI4Params(addrBits = paddrWidth, dataBits = ICacheToL2DataWidth, idBits = 1)
  val core    = Module(new HybridCore(axi, Kconfig.resetPC))

  // RAM is the only AXI slave. SoftMMU checks the configured RAM size before issuing a fetch.
  val addressSpace = 1L << paddrWidth
  val xbar         = Module(
    new AXI4Xbar(
      nMasters   = 1,
      slaveAddrs = Seq(Seq(AXI4AddrSet(0, addressSpace - 1))),
      params     = axi,
    )
  )
  val ram          = Module(new AXI4Memory(addressSpace - ramBase, ramBase, xbar.outParams))
  xbar.io.in(0) <> core.axi
  ram.io        <> xbar.io.out(0)
}
