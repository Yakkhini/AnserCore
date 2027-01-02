// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.sim

import chisel3._
import chisel3.util._
import ansercore.{AnserModule, FrontendMMUIO}

// Transport capacity, independent of the number of implemented PMP entries.
object MMUControl {
  val PMPEntries  = 64
  val PMPCfgWords = PMPEntries / 8
  val PMPWidth    = (PMPCfgWords + PMPEntries) * 64
}

// The producer can be either a software hart or an RTL CSR file.
class MMUControl extends Bundle {
  val privilege = UInt(2.W)
  val mpp       = UInt(2.W)
  val mprv      = Bool()
  val sum       = Bool()
  val mxr       = Bool()
  val satp      = UInt(64.W)
  val pmpcfg    = Vec(MMUControl.PMPCfgWords, UInt(64.W))
  val pmpaddr   = Vec(MMUControl.PMPEntries, UInt(64.W))

  // Physical PCs are unsigned; paged fetches use canonical virtual addresses.
  def fetchAddress(addr: UInt): UInt = {
    val bare = privilege === 3.U || satp(63, 60) === 0.U
    Mux(bare, addr.pad(64), addr.asSInt.pad(64).asUInt)
  }
}

private class SoftMMUDpi extends ExtModule(Map("PMP_ENTRIES" -> MMUControl.PMPEntries)) {
  val clock       = IO(Input(Clock()))
  val reset       = IO(Input(Bool()))
  val valid       = IO(Input(Bool()))
  val privilege   = IO(Input(UInt(8.W)))
  val mpp         = IO(Input(UInt(8.W)))
  val mprv        = IO(Input(Bool()))
  val sum         = IO(Input(Bool()))
  val mxr         = IO(Input(Bool()))
  val satp        = IO(Input(UInt(64.W)))
  val pmp         = IO(Input(UInt(MMUControl.PMPWidth.W)))
  val vaddr       = IO(Input(UInt(64.W)))
  val pmpAddr     = IO(Input(UInt(64.W)))
  val pmaAddr     = IO(Input(UInt(64.W)))
  val paddr       = IO(Output(UInt(64.W)))
  val pageFault   = IO(Output(Bool()))
  val accessFault = IO(Output(Bool()))
  val allowFetch  = IO(Output(Bool()))
  val pma         = IO(Output(UInt(5.W)))

  addResource("/sim/SoftMMUDpi.sv")
}

class SoftMMU extends AnserModule {
  val control     = IO(Input(new MMUControl))
  val frontend    = IO(Flipped(new FrontendMMUIO))
  private val dpi = Module(new SoftMMUDpi)

  // S1 translates a page. Bare and machine-mode requests carry a physical address.
  val req = frontend.itlb.req
  val va  = Cat(req.bits.vpn, 0.U(PageOffsetWidth.W))
  dpi.clock                      := clock
  dpi.reset                      := reset.asBool
  dpi.valid                      := req.valid
  dpi.vaddr                      := control.fetchAddress(va)
  dpi.privilege                  := control.privilege
  dpi.mpp                        := control.mpp
  dpi.mprv                       := control.mprv
  dpi.sum                        := control.sum
  dpi.mxr                        := control.mxr
  dpi.satp                       := control.satp
  dpi.pmp                        := Cat(control.pmpaddr.asUInt, control.pmpcfg.asUInt)
  frontend.itlb.resp.ppn         := dpi.paddr(paddrWidth - 1, PageOffsetWidth)
  frontend.itlb.resp.hit         := true.B // The software walk always completes in S1.
  frontend.itlb.resp.pageFault   := dpi.pageFault
  frontend.itlb.resp.accessFault := dpi.accessFault

  // S2 checks the first halfword at the complete physical address.
  dpi.pmpAddr                  := frontend.pmp.pAddr
  dpi.pmaAddr                  := frontend.pma.pAddr
  frontend.pmp.resp.allowFetch := dpi.allowFetch
  frontend.pmp.resp.allowLoad  := false.B
  frontend.pmp.resp.allowStore := false.B
  frontend.pma.resp.allowFetch := dpi.pma(0)
  frontend.pma.resp.allowLoad  := dpi.pma(1)
  frontend.pma.resp.allowStore := dpi.pma(2)
  frontend.pma.resp.cacheable  := dpi.pma(3)
  frontend.pma.resp.memory     := dpi.pma(4)
}
