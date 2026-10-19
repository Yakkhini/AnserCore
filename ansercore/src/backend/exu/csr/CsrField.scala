// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.ExceptionBits

/** Named bit positions and derived masks for the implemented CSR fields. */
object CsrField {
  private def mask(bits: Int*): BigInt = bits.map(BigInt(1) << _).foldLeft(BigInt(0))(_ | _)

  object Mstatus {
    val SIE                = CsrLayouts.Status.SIE.lsb
    val MIE                = CsrLayouts.Status.MIE.lsb
    val SPIE               = CsrLayouts.Status.SPIE.lsb
    val FS_LO              = CsrLayouts.Status.FS.lsb
    val SUM                = CsrLayouts.Status.SUM.lsb
    val UXL_LO             = CsrLayouts.Status.UXL.lsb
    val SXL_LO             = CsrLayouts.Status.SXL.lsb
    val SD                 = CsrLayouts.Status.SD.lsb
    val SupervisorReadMask = CsrLayout.mask(CsrLayouts.Status.supervisor)
  }

  object Interrupt {
    val SSIP                    = CsrLayouts.Interrupt.SSIP.lsb
    val MSIP                    = CsrLayouts.Interrupt.MSIP.lsb
    val STIP                    = CsrLayouts.Interrupt.STIP.lsb
    val MTIP                    = CsrLayouts.Interrupt.MTIP.lsb
    val SEIP                    = CsrLayouts.Interrupt.SEIP.lsb
    val MEIP                    = CsrLayouts.Interrupt.MEIP.lsb
    val SoftwareWritableMipMask = mask(SSIP, SEIP)
    val MachineDelegationMask   = mask(SSIP, STIP, SEIP)
    val EnableMask              = mask(SSIP, MSIP, STIP, MTIP, SEIP, MEIP)
  }

  object Misa {
    val A                   = 0
    val C                   = 2
    val D                   = 3
    val F                   = 5
    val I                   = 8
    val M                   = 12
    val S                   = 18
    val U                   = 20
    val XlenShift           = 62
    val Xlen64              = 2
    val SupportedExtensions = mask(A, C, D, F, I, M, S, U)
    val Default             = (BigInt(Xlen64) << XlenShift) | SupportedExtensions
  }

  object TrapVector {
    val BaseLo   = CsrLayouts.tvec(1).lsb
    val ModeLo   = CsrLayouts.tvec.head.lsb
    val ModeHi   = CsrLayouts.tvec.head.msb
    val Vectored = 1
    val ModeMask = mask(ModeLo, ModeHi)
    val BaseMask = ((BigInt(1) << 64) - 1) ^ ModeMask
  }

  object Fcsr {
    val FrmLo = CsrLayouts.Fcsr.FRM.lsb
    val FrmHi = CsrLayouts.Fcsr.FRM.msb
  }

  object CsrCommand {
    val Write     = 1
    val SetBits   = 2
    val ClearBits = 3
  }

}

/** Architectural synchronous exception and interrupt cause numbers. */
object TrapCause {
  val InstructionAddressMisaligned = 0
  val InstructionAccessFault       = 1
  val IllegalInstruction           = 2
  val Breakpoint                   = 3
  val LoadAddressMisaligned        = 4
  val LoadAccessFault              = 5
  val StoreAddressMisaligned       = 6
  val StoreAccessFault             = 7
  val EnvironmentCallFromU         = 8
  val EnvironmentCallFromS         = 9
  val EnvironmentCallFromM         = 11
  val InstructionPageFault         = 12
  val LoadPageFault                = 13
  val StorePageFault               = 15

  val SupervisorSoftwareInterrupt = 1
  val MachineSoftwareInterrupt    = 3
  val SupervisorTimerInterrupt    = 5
  val MachineTimerInterrupt       = 7
  val SupervisorExternalInterrupt = 9
  val MachineExternalInterrupt    = 11
}

/** Backend exception bitmap positions are distinct from architectural mcause numbers. */
object ExceptionCause {
  private val order = Seq(
    ExceptionBits.fetchPageFault     -> TrapCause.InstructionPageFault,
    ExceptionBits.fetchAccessFault   -> TrapCause.InstructionAccessFault,
    ExceptionBits.illegalInstruction -> TrapCause.IllegalInstruction,
    ExceptionBits.fetchMisaligned    -> TrapCause.InstructionAddressMisaligned,
    ExceptionBits.ecallU             -> TrapCause.EnvironmentCallFromU,
    ExceptionBits.ecallS             -> TrapCause.EnvironmentCallFromS,
    ExceptionBits.ecallM             -> TrapCause.EnvironmentCallFromM,
    ExceptionBits.breakpoint         -> TrapCause.Breakpoint,
    ExceptionBits.loadMisaligned     -> TrapCause.LoadAddressMisaligned,
    ExceptionBits.storeMisaligned    -> TrapCause.StoreAddressMisaligned,
    ExceptionBits.loadPageFault      -> TrapCause.LoadPageFault,
    ExceptionBits.storePageFault     -> TrapCause.StorePageFault,
    ExceptionBits.loadAccessFault    -> TrapCause.LoadAccessFault,
    ExceptionBits.storeAccessFault   -> TrapCause.StoreAccessFault,
  )

  def rank(bits: UInt): UInt = PriorityMux(order.zipWithIndex.map { case ((bit, _), rank) =>
    bits(bit) -> rank.U(5.W)
  } :+ (true.B -> 31.U(5.W)))

  def code(bits: UInt): UInt = PriorityMux(order.map { case (bit, cause) =>
    bits(bit) -> cause.U(6.W)
  } :+ (true.B -> 0.U(6.W)))

  def prefer(incoming: UInt, old: UInt): Bool = incoming.orR && (!old.orR || rank(incoming) < rank(old))
}
