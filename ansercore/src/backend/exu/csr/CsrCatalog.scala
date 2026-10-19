// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._

/** Architectural privilege encodings from the RISC-V privileged architecture. */
object Privilege {
  val U = 0
  val S = 1
  val M = 3

  val UValue = U.U(2.W)
  val SValue = S.U(2.W)
  val MValue = M.U(2.W)
}

/** CSR addresses implemented by this core. Keep addresses here, not at their use sites. */
object CsrAddress {
  // Floating-point state (Unprivileged ISA, F extension).
  val fflags = 0x001
  val frm    = 0x002
  val fcsr   = 0x003

  // Supervisor-level CSRs (Privileged ISA, Supervisor chapter).
  val sstatus    = 0x100
  val sie        = 0x104
  val stvec      = 0x105
  val scounteren = 0x106
  val sscratch   = 0x140
  val sepc       = 0x141
  val scause     = 0x142
  val stval      = 0x143
  val sip        = 0x144
  val stimecmp   = 0x14d
  val satp       = 0x180

  // Machine-level CSRs (Privileged ISA, Machine chapter).
  val mstatus       = 0x300
  val misa          = 0x301
  val medeleg       = 0x302
  val mideleg       = 0x303
  val mie           = 0x304
  val mtvec         = 0x305
  val mcounteren    = 0x306
  val menvcfg       = 0x30a
  val mcountinhibit = 0x320
  val mscratch      = 0x340
  val mepc          = 0x341
  val mcause        = 0x342
  val mtval         = 0x343
  val mip           = 0x344
  val pmpcfg0       = 0x3a0
  val pmpcfg2       = 0x3a2
  val pmpaddr0      = 0x3b0

  // Machine counter storage and its lower-privilege read-only views.
  val mcycle   = 0xb00
  val minstret = 0xb02
  val cycle    = 0xc00
  val time     = 0xc01
  val instret  = 0xc02

  // Machine identification CSRs.
  val mvendorid = 0xf11
  val marchid   = 0xf12
  val mimpid    = 0xf13
  val mhartid   = 0xf14
}

/** An alias maps public fields onto the named fields of one backing CSR. */
final case class CsrAlias(owner: Int, writableFields: Set[String])
final case class CsrDefinition(
  name:                   String,
  address:                Int,
  fields:                 Seq[CsrFieldDef],
  requiresRefetchOnWrite: Boolean,
  specSection:            String,
  alias:                  Option[CsrAlias] = None,
) {
  CsrLayout.check(fields)
  require(address >= 0 && address < 4096 && specSection.nonEmpty)
  val minimumPrivilege: Int = (address >> 8) & 3
  val readOnly: Boolean     = (address >> 10) == 3
  val writableMask: BigInt  = CsrLayout.mask(fields.filter(f => f.access != CsrAccess.RO))
}

/** Field layouts are the authority for bit positions, legality, reset and documentation. */
object CsrLayouts {
  import CsrAccess._
  private def bit(n: String, b: Int, d: String) = CsrFieldDef(n, b, b, RW, d)
  object Status    {
    val SIE        = bit("SIE", 1, "Supervisor global interrupt enable")
    val MIE        = bit("MIE", 3, "Machine global interrupt enable")
    val SPIE       = bit("SPIE", 5, "SIE saved on supervisor trap entry")
    val MPIE       = bit("MPIE", 7, "MIE saved on machine trap entry")
    val SPP        = CsrFieldDef("SPP", 8, 8, WARL, "Previous supervisor privilege: 0=U, 1=S", legalValues = Seq(0, 1))
    val MPP        = CsrFieldDef(
      "MPP",
      12,
      11,
      WARL,
      "Previous machine privilege; reserved encoding 2 writes as zero",
      legalValues = Seq(0, 1, 3),
    )
    val FS         =
      CsrFieldDef("FS", 14, 13, WARL, "Floating-point state: Off/Initial/Clean/Dirty", legalValues = Seq(0, 1, 2, 3))
    val MPRV       = bit("MPRV", 17, "Use MPP as the effective privilege for data accesses")
    val SUM        = bit("SUM", 18, "Supervisor access to user pages; MMU integration is pending")
    val MXR        = bit("MXR", 19, "Permit reads from executable pages; MMU integration is pending")
    val TVM        = bit("TVM", 20, "Trap supervisor page-table management instructions")
    val TW         = bit("TW", 21, "Control lower-privilege WFI execution")
    val TSR        = bit("TSR", 22, "Trap supervisor SRET execution")
    val UXL        = CsrFieldDef("UXL", 33, 32, RO, "User XLEN fixed at 64", reset = 2, stored = false)
    val SXL        = CsrFieldDef("SXL", 35, 34, RO, "Supervisor XLEN fixed at 64", reset = 2, stored = false)
    val SD         = CsrFieldDef("SD", 63, 63, RO, "Reads as one when FS is Dirty", stored = false)
    val all        = Seq(SIE, MIE, SPIE, MPIE, SPP, MPP, FS, MPRV, SUM, MXR, TVM, TW, TSR, UXL, SXL, SD)
    val supervisor = Seq(SIE, SPIE, SPP, FS, SUM, MXR, UXL, SD)
    val mret       = Seq(MIE, MPIE, MPP, MPRV)
    val sret       = Seq(SIE, SPIE, SPP, MPRV)
    val trapM      = Seq(MIE, MPIE, MPP)
    val trapS      = Seq(SIE, SPIE, SPP)
  }
  object Interrupt {
    val SSIP             = bit("SSIP", 1, "Supervisor software interrupt")
    val MSIP             = bit("MSIP", 3, "Machine software interrupt")
    val STIP             = bit("STIP", 5, "Supervisor timer interrupt")
    val MTIP             = bit("MTIP", 7, "Machine timer interrupt")
    val SEIP             = bit("SEIP", 9, "Supervisor external interrupt")
    val MEIP             = bit("MEIP", 11, "Machine external interrupt")
    val all              = Seq(SSIP, MSIP, STIP, MTIP, SEIP, MEIP)
    val supervisor       = Seq(SSIP, STIP, SEIP)
    val enable           =
      all.map(f => f.copy(name = f.name.dropRight(1) + "E", access = WARL, description = f.description + " enable"))
    val supervisorEnable = enable.filter(f => supervisor.exists(_.lsb == f.lsb))
    val delegation       =
      supervisor.map(f =>
        f.copy(name = f.name.dropRight(1), access = WARL, description = f.description + " delegated to supervisor mode")
      )
    val pending          = all.map(f => if (supervisor.contains(f)) f else f.copy(access = RO, stored = false))
  }
  object Fcsr      {
    val NX    = bit("NX", 0, "Inexact result flag")
    val UF    = bit("UF", 1, "Underflow flag")
    val OF    = bit("OF", 2, "Overflow flag")
    val DZ    = bit("DZ", 3, "Divide-by-zero flag")
    val NV    = bit("NV", 4, "Invalid operation flag")
    val FRM   = CsrFieldDef(
      "FRM",
      7,
      5,
      RW,
      "Dynamic rounding mode; consuming FP instructions check stored reserved encodings",
    )
    val flags = Seq(NX, UF, OF, DZ, NV)
    val all   = flags :+ FRM
    val frm   = FRM.copy(msb = 2, lsb = 0)
  }
  object Counter   {
    val CY      = bit("CY", 0, "Cycle counter control").copy(access = WARL)
    val TM      = bit("TM", 1, "Time counter access control").copy(access = WARL)
    val IR      = bit("IR", 2, "Retired-instruction counter control").copy(access = WARL)
    val enable  = Seq(CY, TM, IR)
    val inhibit = Seq(CY, IR)
  }
  val STCE = bit("STCE", 63, "Enable Sstc; software supplies STIP when disabled")
  val epc = Seq(CsrFieldDef("PC", 63, 1, WARL, "Resume PC; IALIGN=16 forces bit zero to zero"))
  val tvec = Seq(
    CsrFieldDef("MODE", 1, 0, WARL, "0=Direct, 1=Vectored; other writes map to zero", legalValues = Seq(0, 1)),
    CsrFieldDef("BASE", 63, 2, WARL, "Four-byte-aligned trap vector base"),
  )
  val satp = Seq(
    CsrFieldDef("PPN", 43, 0, WARL, "Physical page number of the root page table"),
    CsrFieldDef("ASID", 59, 44, WARL, "Address-space identifier"),
    CsrFieldDef("MODE", 63, 60, WARL, "0=Bare, 8=Sv39, 9=Sv48", legalValues = Seq(0, 8, 9)),
  )
  val cause = Seq(
    CsrFieldDef(
      "CODE",
      62,
      0,
      WLRL,
      "Exception or interrupt cause; this implementation retains all written encodings",
    ),
    bit("INTERRUPT", 63, "One for interrupt, zero for synchronous exception"),
  )
  def word(description: String, reset: BigInt = 0, access: CsrAccess = RW, stored: Boolean = true): Seq[CsrFieldDef] =
    Seq(CsrFieldDef("VALUE", 63, 0, access, description, reset = reset, stored = stored))
  def pmpConfig(base: Int): Seq[CsrFieldDef] =
    (0 until 8).flatMap { slot =>
      val index = base + slot
      val low   = slot * 8
      Seq(
        CsrFieldDef(
          s"PMP${index}_RWX",
          low + 2,
          low,
          WARL,
          s"PMP entry $index read, write and execute permissions",
          legalValues = Seq(0, 1, 3, 5, 7),
        ),
        CsrFieldDef(s"PMP${index}_A", low + 4, low + 3, WARL, s"PMP entry $index address-matching mode"),
        CsrFieldDef(s"PMP${index}_L", low + 7, low + 7, WARL, s"PMP entry $index lock bit"),
      )
    }
  val delegation = Seq(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 12, 13, 15).map(i =>
    CsrFieldDef(s"CAUSE_$i", i, i, WARL, s"Delegate exception cause $i to supervisor mode")
  )
}

object CsrCatalog {
  import CsrAddress._
  import CsrLayouts._
  import CsrAccess._
  private val machine                                                                 = "_machine_interrupt_mip_and_mie_registers"
  private val counters                                                                = "_hardware_performance_monitor"
  private def d(n:        String, a: Int, f: Seq[CsrFieldDef], r: Boolean, s: String) = CsrDefinition(n, a, f, r, s)
  private def alias(
    n:     String,
    a:     Int,
    owner: CsrDefinition,
    f:     Seq[CsrFieldDef],
    w:     Set[String],
    r:     Boolean,
    s:     String,
  )                                                                                   =
    CsrDefinition(n, a, f, r, s, Some(CsrAlias(owner.address, w)))
  val Mstatus                                                                         = d("mstatus", mstatus, Status.all, true, "sec:mstatus")
  val Fcsr                                                                            = d("fcsr", fcsr, CsrLayouts.Fcsr.all, true, "sec:fcsr")
  val Mie                                                                             = d("mie", mie, Interrupt.enable, false, machine)
  val Mip                                                                             = d("mip", mip, Interrupt.pending, false, machine)
  val Mcycle                                                                          = d("mcycle", mcycle, word("Cycle count"), false, counters)
  val Minstret                                                                        = d("minstret", minstret, word("Retired instruction count"), false, counters)
  val owners: Seq[CsrDefinition]                                                      = Seq(
    Mstatus,
    Fcsr,
    Mie,
    Mip,
    Mcycle,
    Minstret,
    d("satp", CsrAddress.satp, CsrLayouts.satp, true, "satp"),
    d(
      "misa",
      misa,
      Seq(
        CsrFieldDef(
          "EXTENSIONS",
          25,
          0,
          WARL,
          "Fixed implemented ISA extensions",
          reset                                                    = CsrField.Misa.SupportedExtensions,
          stored                                                   = false,
        ),
        CsrFieldDef("MXL", 63, 62, WARL, "XLEN fixed at 64", reset = 2, stored = false),
      ),
      true,
      "misa",
    ),
    d("medeleg", medeleg, delegation, false, "_machine_trap_delegation_medeleg_and_mideleg_registers"),
    d("mideleg", mideleg, Interrupt.delegation, false, "_machine_trap_delegation_medeleg_and_mideleg_registers"),
    d("mtvec", mtvec, tvec, false, "_machine_trap_vector_base_address_mtvec_register"),
    d("stvec", stvec, tvec, false, "_supervisor_trap_vector_base_address_stvec_register"),
    d("mscratch", mscratch, word("Machine software scratch register"), false, "_machine_scratch_mscratch_register"),
    d(
      "sscratch",
      sscratch,
      word("Supervisor software scratch register"),
      false,
      "_supervisor_scratch_sscratch_register",
    ),
    d("mepc", mepc, epc, false, "_machine_exception_program_counter_mepc_register"),
    d("sepc", sepc, epc, false, "_supervisor_exception_program_counter_sepc_register"),
    d("mcause", mcause, cause, false, "mcause"),
    d("scause", scause, cause, false, "scause"),
    d(
      "mtval",
      mtval,
      word("Machine trap auxiliary information", access = WARL),
      false,
      "_machine_trap_value_mtval_register",
    ),
    d(
      "stval",
      stval,
      word("Supervisor trap auxiliary information", access = WARL),
      false,
      "_supervisor_trap_value_stval_register",
    ),
    d("mcounteren", mcounteren, Counter.enable, false, "mcounteren"),
    d("scounteren", scounteren, Counter.enable, false, "_counter_enable_scounteren_register"),
    d("mcountinhibit", mcountinhibit, Counter.inhibit, false, "_machine_counter_inhibit_mcountinhibit_register"),
    d("menvcfg", menvcfg, Seq(STCE), false, "sec:menvcfg"),
    d("stimecmp", stimecmp, word("Supervisor timer comparison value", (BigInt(1) << 64) - 1), false, "stimecmp"),
    d(
      "time",
      time,
      word("Latest valid platform time, or zero before the first sample", access = RO, stored = false),
      false,
      "ext:zicntr",
    ),
    d(
      "mvendorid",
      mvendorid,
      word("Unspecified vendor ID; reads as zero", access = RO, stored = false),
      false,
      "_machine_vendor_id_mvendorid_register",
    ),
    d(
      "marchid",
      marchid,
      word("Unspecified architecture ID; reads as zero", access = RO, stored = false),
      false,
      "_machine_architecture_id_marchid_register",
    ),
    d(
      "mimpid",
      mimpid,
      word("Unspecified implementation ID; reads as zero", access = RO, stored = false),
      false,
      "_machine_implementation_id_mimpid_register",
    ),
    d(
      "mhartid",
      mhartid,
      word("Platform-provided hart ID", access = RO, stored = false),
      false,
      "_hart_id_mhartid_register",
    ),
  ) ++ Seq(
    d("pmpcfg0", pmpcfg0, pmpConfig(0), true, "pmp"),
    d("pmpcfg2", pmpcfg2, pmpConfig(8), true, "pmp"),
  ) ++ (0 until 16).map(i =>
    d(s"pmpaddr$i", pmpaddr0 + i, Seq(CsrFieldDef("ADDR", 53, 0, WARL, s"PMP entry $i address")), true, "pmp")
  )
  val aliases: Seq[CsrDefinition]                                                     = Seq(
    alias(
      "sstatus",
      sstatus,
      Mstatus,
      Status.supervisor,
      Status.supervisor.filter(_.stored).map(_.name).toSet,
      true,
      "sstatus",
    ),
    alias(
      "fflags",
      fflags,
      Fcsr,
      CsrLayouts.Fcsr.flags,
      CsrLayouts.Fcsr.flags.map(_.name).toSet,
      true,
      "sec:fcsr",
    ),
    alias("frm", frm, Fcsr, Seq(CsrLayouts.Fcsr.frm), Set("FRM"), true, "sec:fcsr"),
    alias(
      "sie",
      sie,
      Mie,
      Interrupt.supervisorEnable,
      Interrupt.supervisorEnable.map(_.name).toSet,
      false,
      "_supervisor_interrupt_sip_and_sie_registers",
    ),
    alias(
      "sip",
      sip,
      Mip,
      Interrupt.supervisor.map(f => if (f.name == "SSIP") f else f.copy(access = RO)),
      Set("SSIP"),
      false,
      "_supervisor_interrupt_sip_and_sie_registers",
    ),
    alias("cycle", cycle, Mcycle, Mcycle.fields.map(_.copy(access = RO)), Set.empty, false, "ext:zicntr"),
    alias("instret", instret, Minstret, Minstret.fields.map(_.copy(access = RO)), Set.empty, false, "ext:zicntr"),
  )
  val definitions: Seq[CsrDefinition]                                                 = (owners ++ aliases).sortBy(_.address)
  require(definitions.map(_.address).distinct.size == definitions.size, "duplicate CSR address")
  private val byAddress                                                               = definitions.map(d => d.address -> d).toMap
  aliases.foreach { a =>
    val owner = byAddress(a.alias.get.owner)
    require(
      a.fields.forall(f => owner.fields.exists(o => o.name == f.name && o.width == f.width)),
      "invalid alias field",
    )
    require(a.alias.get.writableFields.subsetOf(a.fields.map(_.name).toSet))
    require(
      a.alias.get.writableFields.forall(n => owner.fields.exists(f => f.name == n && f.stored && f.access != RO)),
      "alias cannot write a constant or read-only owner field",
    )
  }
  def definition(address: Int): Option[CsrDefinition]                                 = byAddress.get(address)
  def required(address:   Int): CsrDefinition                                         = byAddress(address)
}
