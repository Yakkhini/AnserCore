// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

/** Hart-local implementation; platform interrupt controllers remain outside the core. */
final case class CSRParams(misa: BigInt = CSRField.MISA.Default) {
  require(misa >= 0 && misa.bitLength <= 64)
}
class CSRPlatformIO                          extends Bundle {
  val meip   = Bool()
  val msip   = Bool()
  val mtip   = Bool()
  val seip   = Bool()
  val time   = Valid(UInt(64.W))
  val hartID = UInt(64.W)
}
class InterruptInfo                          extends Bundle {
  val cause           = UInt(6.W)
  val targetPrivilege = UInt(2.W)
}
class TrapRequest(val params: BundleParams)  extends Bundle {
  // Inclusive flush start, encoded as a full ROB pointer including its wrap bit.
  val flushStartROBIdx = UInt(params.robIndexWidth.W)
  val pc               = UInt(params.pcWidth.W)
  val cause            = UInt(6.W)
  val trapValue        = UInt(params.xlen.W)
  val isInterrupt      = Bool()
  val targetPrivilege  = UInt(2.W)
}
class TrapResponse(val params: BundleParams) extends Bundle {
  // Echo the accepted request's boundary so ROB can reject a stale response.
  val flushStartROBIdx = UInt(params.robIndexWidth.W)
  val target           = UInt(params.pcWidth.W)
}
class CSRWrite                               extends Bundle {
  val addr = UInt(12.W)
  val data = UInt(64.W)
}

/** CSR state reduced to predicates consumed by Decode. */
class CSRDecodeState extends Bundle {
  val fsOff                = Bool()
  val frmIllegal           = Bool()
  val wfiIllegal           = Bool()
  val wrsNTOIllegal        = Bool()
  val sretIllegal          = Bool()
  val mretIllegal          = Bool()
  val sfenceVMAIllegal     = Bool()
  val cboZeroIllegal       = Bool()
  val cboCleanFlushIllegal = Bool()
  val cboInvalIllegal      = Bool()
}

/** Writable/readable M-mode architectural state. CSR aliases are deliberately not duplicated here. */
class MachineCSRState extends Bundle {
  val mstatus       = UInt(64.W)
  val medeleg       = UInt(64.W)
  val mideleg       = UInt(64.W)
  val mie           = UInt(64.W)
  val mip           = UInt(64.W) // only software-owned pending bits are stored
  val mtvec         = UInt(64.W)
  val mscratch      = UInt(64.W)
  val mepc          = UInt(64.W)
  val mcause        = UInt(64.W)
  val mtval         = UInt(64.W)
  val mcounteren    = UInt(64.W)
  val mcountinhibit = UInt(64.W)
  val menvcfg       = UInt(64.W)
  val mcycle        = UInt(64.W)
  val minstret      = UInt(64.W)
}

/** S-mode storage only; sstatus/sie/sip are projections of M-mode state, not extra registers. */
class SupervisorCSRState extends Bundle {
  val stvec      = UInt(64.W)
  val sscratch   = UInt(64.W)
  val sepc       = UInt(64.W)
  val scause     = UInt(64.W)
  val stval      = UInt(64.W)
  val scounteren = UInt(64.W)
  val stimecmp   = UInt(64.W)
}

/** Translation state shared by backend fetch-address checks and the functional MMU model. */
class CSRMMUContext extends Bundle {
  val satp       = UInt(64.W)
  val privilege  = UInt(2.W)
  val mstatus    = UInt(64.W)
  val pmpConfig  = Vec(2, UInt(64.W))
  val pmpAddress = Vec(16, UInt(64.W))
}

/** Unprivileged floating-point CSRs; fflags and frm are views into fcsr. */
class UnprivilegedCSRState extends Bundle {
  val fcsr = UInt(8.W)
}

/** Architectural state snapshot, grouped by the CSR bank that owns each stored value. */
class CSRState extends Bundle {
  val privilege    = UInt(2.W)
  val machine      = new MachineCSRState
  val supervisor   = new SupervisorCSRState
  val unprivileged = new UnprivilegedCSRState
  // cycle/instret/time and sstatus/sie/sip are read-only or filtered CSR views, not storage.
}
