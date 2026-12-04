package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

/** Hart-local implementation; platform interrupt controllers remain outside the core. */
final case class AnsCsrParams(misa: BigInt = (BigInt(2) << 62) | 0x140104) {
  require(misa >= 0 && misa.bitLength <= 64)
}
class AnsCsrPlatformIO                          extends Bundle {
  val meip   = Bool()
  val msip   = Bool()
  val mtip   = Bool()
  val seip   = Bool()
  val time   = Valid(UInt(64.W))
  val hartId = UInt(64.W)
}
class AnsInterruptInfo                          extends Bundle {
  val cause           = UInt(6.W)
  val targetPrivilege = UInt(2.W)
}
class AnsTrapRequest(val params: BundleParams)  extends Bundle {
  val cut             = UInt(params.robIndexWidth.W)
  val pc              = UInt(params.pcWidth.W)
  val cause           = UInt(6.W)
  val trapValue       = UInt(params.xlen.W)
  val isInterrupt     = Bool()
  val targetPrivilege = UInt(2.W)
}
class AnsTrapResponse(val params: BundleParams) extends Bundle {
  val cut    = UInt(params.robIndexWidth.W)
  val target = UInt(params.pcWidth.W)
}
class AnsCsrWrite                               extends Bundle {
  val addr = UInt(12.W)
  val data = UInt(64.W)
}
class AnsCsrState                               extends Bundle {
  val privilege     = UInt(2.W)
  val mstatus       = UInt(64.W)
  val medeleg       = UInt(64.W)
  val mideleg       = UInt(64.W)
  val mie           = UInt(64.W)
  val mip           = UInt(64.W) // software-owned bits only
  val mtvec         = UInt(64.W)
  val mscratch      = UInt(64.W)
  val mepc          = UInt(64.W)
  val mcause        = UInt(64.W)
  val mtval         = UInt(64.W)
  val stvec         = UInt(64.W)
  val sscratch      = UInt(64.W)
  val sepc          = UInt(64.W)
  val scause        = UInt(64.W)
  val stval         = UInt(64.W)
  val mcounteren    = UInt(64.W)
  val scounteren    = UInt(64.W)
  val mcountinhibit = UInt(64.W)
  val menvcfg       = UInt(64.W)
  val stimecmp      = UInt(64.W)
  val mcycle        = UInt(64.W)
  val minstret      = UInt(64.W)
  val fcsr          = UInt(8.W)
}
class AnsCsrTrapEvent                           extends Bundle {
  val privilege = UInt(2.W)
  val epc       = UInt(64.W)
  val cause     = UInt(64.W)
  val tval      = UInt(64.W)
}
