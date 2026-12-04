package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.ExceptionBits

object AnsCsrField {
  val interruptMask                                              = BigInt(0xaaa)
  val delegationMask                                             = BigInt(0x222)
  val statusMask                                                 = BigInt(0x7e79aa)
  val supervisorMask                                             = BigInt(0xc6122)
  val exceptionMask                                              = Seq(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 12, 13, 15).map(BigInt(1) << _).reduce(_ | _)
  def replace(old: UInt, value: UInt, mask: BigInt): UInt        =
    (old & (~mask & ((BigInt(1) << 64) - 1)).U(64.W)) | (value & mask.U(64.W))
  def bit(old:        UInt, index: Int, value: Bool): UInt       = replace(old, value.asUInt << index, BigInt(1) << index)
  def statusRead(raw: UInt): UInt                                = raw | (BigInt(10) << 32).U(64.W) | ((raw(14, 13) === 3.U).asUInt << 63)
  def tvec(value:     UInt): UInt                                = Cat(value(63, 2), 0.U(1.W), value(1, 0) === 1.U)
}

/** Backend bitmap order is unrelated to architectural cause numbering. */
object AnsExceptionCause {
  private val order                           = Seq(
    ExceptionBits.fetchPageFault     -> 12,
    ExceptionBits.fetchAccessFault   -> 1,
    ExceptionBits.illegalInstruction -> 2,
    ExceptionBits.fetchMisaligned    -> 0,
    ExceptionBits.ecallU             -> 8,
    ExceptionBits.ecallS             -> 9,
    ExceptionBits.ecallM             -> 11,
    ExceptionBits.breakpoint         -> 3,
    ExceptionBits.loadMisaligned     -> 4,
    ExceptionBits.storeMisaligned    -> 6,
    ExceptionBits.loadPageFault      -> 13,
    ExceptionBits.storePageFault     -> 15,
    ExceptionBits.loadAccessFault    -> 5,
    ExceptionBits.storeAccessFault   -> 7,
  )
  def rank(bits: UInt): UInt                  = PriorityMux(order.zipWithIndex.map { case ((bit, _), rank) =>
    bits(bit) -> rank.U(5.W)
  } :+ (true.B -> 31.U(5.W)))
  def code(bits: UInt): UInt                  = PriorityMux(order.map { case (bit, code) =>
    bits(bit) -> code.U(6.W)
  } :+ (true.B -> 0.U(6.W)))
  def prefer(incoming: UInt, old: UInt): Bool = incoming.orR && (!old.orR || rank(incoming) < rank(old))
}
