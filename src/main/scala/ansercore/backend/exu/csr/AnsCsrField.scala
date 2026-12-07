package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.ExceptionBits

/** Named bit positions and derived masks for the implemented CSR fields. */
object AnsCsrField {
  private def mask(bits: Int*): BigInt = bits.map(BigInt(1) << _).foldLeft(BigInt(0))(_ | _)

  object Mstatus {
    val SIE                = AnsCsrLayouts.Status.SIE.lsb
    val MIE                = AnsCsrLayouts.Status.MIE.lsb
    val SPIE               = AnsCsrLayouts.Status.SPIE.lsb
    val FS_LO              = AnsCsrLayouts.Status.FS.lsb
    val SUM                = AnsCsrLayouts.Status.SUM.lsb
    val UXL_LO             = AnsCsrLayouts.Status.UXL.lsb
    val SXL_LO             = AnsCsrLayouts.Status.SXL.lsb
    val SD                 = AnsCsrLayouts.Status.SD.lsb
    val SupervisorReadMask = AnsCsrLayout.mask(AnsCsrLayouts.Status.supervisor)
  }

  object Interrupt {
    val SSIP                    = AnsCsrLayouts.Interrupt.SSIP.lsb
    val MSIP                    = AnsCsrLayouts.Interrupt.MSIP.lsb
    val STIP                    = AnsCsrLayouts.Interrupt.STIP.lsb
    val MTIP                    = AnsCsrLayouts.Interrupt.MTIP.lsb
    val SEIP                    = AnsCsrLayouts.Interrupt.SEIP.lsb
    val MEIP                    = AnsCsrLayouts.Interrupt.MEIP.lsb
    val SoftwareWritableMipMask = mask(SSIP, SEIP)
    val MachineDelegationMask   = mask(SSIP, STIP, SEIP)
    val EnableMask              = mask(SSIP, MSIP, STIP, MTIP, SEIP, MEIP)
  }

  object Misa {
    val C                   = 2
    val I                   = 8
    val S                   = 18
    val U                   = 20
    val XlenShift           = 62
    val Xlen64              = 2
    val SupportedExtensions = mask(C, I, S, U)
    val Default             = (BigInt(Xlen64) << XlenShift) | SupportedExtensions
  }

  object TrapVector {
    val BaseLo   = AnsCsrLayouts.tvec(1).lsb
    val ModeLo   = AnsCsrLayouts.tvec.head.lsb
    val ModeHi   = AnsCsrLayouts.tvec.head.msb
    val Vectored = 1
    val ModeMask = mask(ModeLo, ModeHi)
    val BaseMask = ((BigInt(1) << 64) - 1) ^ ModeMask
  }

  object Fcsr {
    val FrmLo = AnsCsrLayouts.Fcsr.FRM.lsb
    val FrmHi = AnsCsrLayouts.Fcsr.FRM.msb
  }

  object CsrCommand {
    val Write     = 1
    val SetBits   = 2
    val ClearBits = 3
  }

}

/** Architectural synchronous exception and interrupt cause numbers. */
object AnsTrapCause {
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
object AnsExceptionCause {
  private val order = Seq(
    ExceptionBits.fetchPageFault     -> AnsTrapCause.InstructionPageFault,
    ExceptionBits.fetchAccessFault   -> AnsTrapCause.InstructionAccessFault,
    ExceptionBits.illegalInstruction -> AnsTrapCause.IllegalInstruction,
    ExceptionBits.fetchMisaligned    -> AnsTrapCause.InstructionAddressMisaligned,
    ExceptionBits.ecallU             -> AnsTrapCause.EnvironmentCallFromU,
    ExceptionBits.ecallS             -> AnsTrapCause.EnvironmentCallFromS,
    ExceptionBits.ecallM             -> AnsTrapCause.EnvironmentCallFromM,
    ExceptionBits.breakpoint         -> AnsTrapCause.Breakpoint,
    ExceptionBits.loadMisaligned     -> AnsTrapCause.LoadAddressMisaligned,
    ExceptionBits.storeMisaligned    -> AnsTrapCause.StoreAddressMisaligned,
    ExceptionBits.loadPageFault      -> AnsTrapCause.LoadPageFault,
    ExceptionBits.storePageFault     -> AnsTrapCause.StorePageFault,
    ExceptionBits.loadAccessFault    -> AnsTrapCause.LoadAccessFault,
    ExceptionBits.storeAccessFault   -> AnsTrapCause.StoreAccessFault,
  )

  def rank(bits: UInt): UInt = PriorityMux(order.zipWithIndex.map { case ((bit, _), rank) =>
    bits(bit) -> rank.U(5.W)
  } :+ (true.B -> 31.U(5.W)))

  def code(bits: UInt): UInt = PriorityMux(order.map { case (bit, cause) =>
    bits(bit) -> cause.U(6.W)
  } :+ (true.B -> 0.U(6.W)))

  def prefer(incoming: UInt, old: UInt): Bool = incoming.orR && (!old.orR || rank(incoming) < rank(old))
}
