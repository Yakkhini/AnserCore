// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.ExceptionBits

/** Named bit positions and derived masks for the implemented CSR fields. */
object CSRField {
  private def mask(bits: Int*): BigInt = bits.map(BigInt(1) << _).foldLeft(BigInt(0))(_ | _)

  object Mstatus {
    val SIE                = CSRLayouts.Status.SIE.lsb
    val MIE                = CSRLayouts.Status.MIE.lsb
    val SPIE               = CSRLayouts.Status.SPIE.lsb
    val FSLo               = CSRLayouts.Status.FS.lsb
    val SUM                = CSRLayouts.Status.SUM.lsb
    val UXLLo              = CSRLayouts.Status.UXL.lsb
    val SXLLo              = CSRLayouts.Status.SXL.lsb
    val SD                 = CSRLayouts.Status.SD.lsb
    val SupervisorReadMask = CSRLayout.mask(CSRLayouts.Status.supervisor)
  }

  object Interrupt {
    val SSIP                    = CSRLayouts.Interrupt.SSIP.lsb
    val MSIP                    = CSRLayouts.Interrupt.MSIP.lsb
    val STIP                    = CSRLayouts.Interrupt.STIP.lsb
    val MTIP                    = CSRLayouts.Interrupt.MTIP.lsb
    val SEIP                    = CSRLayouts.Interrupt.SEIP.lsb
    val MEIP                    = CSRLayouts.Interrupt.MEIP.lsb
    val SoftwareWritableMIPMask = mask(SSIP, SEIP)
    val MachineDelegationMask   = mask(SSIP, STIP, SEIP)
    val EnableMask              = mask(SSIP, MSIP, STIP, MTIP, SEIP, MEIP)
  }

  object MISA {
    val A                   = 0
    val C                   = 2
    val D                   = 3
    val F                   = 5
    val I                   = 8
    val M                   = 12
    val S                   = 18
    val U                   = 20
    val XLENShift           = 62
    val XLEN64              = 2
    val SupportedExtensions = mask(A, C, D, F, I, M, S, U)
    val Default             = (BigInt(XLEN64) << XLENShift) | SupportedExtensions
  }

  object TrapVector {
    val BaseLo   = CSRLayouts.tvec(1).lsb
    val ModeLo   = CSRLayouts.tvec.head.lsb
    val ModeHi   = CSRLayouts.tvec.head.msb
    val Vectored = 1
    val ModeMask = mask(ModeLo, ModeHi)
    val BaseMask = ((BigInt(1) << 64) - 1) ^ ModeMask
  }

  object FCSR {
    val FRMLo = CSRLayouts.FCSR.FRM.lsb
    val FRMHi = CSRLayouts.FCSR.FRM.msb
  }

  object CSRCommand {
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
    ExceptionBits.FetchPageFault     -> TrapCause.InstructionPageFault,
    ExceptionBits.FetchAccessFault   -> TrapCause.InstructionAccessFault,
    ExceptionBits.IllegalInstruction -> TrapCause.IllegalInstruction,
    ExceptionBits.FetchMisaligned    -> TrapCause.InstructionAddressMisaligned,
    ExceptionBits.EcallU             -> TrapCause.EnvironmentCallFromU,
    ExceptionBits.EcallS             -> TrapCause.EnvironmentCallFromS,
    ExceptionBits.EcallM             -> TrapCause.EnvironmentCallFromM,
    ExceptionBits.Breakpoint         -> TrapCause.Breakpoint,
    ExceptionBits.LoadMisaligned     -> TrapCause.LoadAddressMisaligned,
    ExceptionBits.StoreMisaligned    -> TrapCause.StoreAddressMisaligned,
    ExceptionBits.LoadPageFault      -> TrapCause.LoadPageFault,
    ExceptionBits.StorePageFault     -> TrapCause.StorePageFault,
    ExceptionBits.LoadAccessFault    -> TrapCause.LoadAccessFault,
    ExceptionBits.StoreAccessFault   -> TrapCause.StoreAccessFault,
  )

  def rank(bits: UInt): UInt = PriorityMux(order.zipWithIndex.map { case ((bit, _), rank) =>
    bits(bit) -> rank.U(5.W)
  } :+ (true.B -> 31.U(5.W)))

  def code(bits: UInt): UInt = PriorityMux(order.map { case (bit, cause) =>
    bits(bit) -> cause.U(6.W)
  } :+ (true.B -> 0.U(6.W)))

  def prefer(incoming: UInt, old: UInt): Bool = incoming.orR && (!old.orR || rank(incoming) < rank(old))
}
