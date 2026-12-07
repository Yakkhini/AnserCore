/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

final case class ChiParams(
  addrBits:      Int            = 48,
  nodeIdBits:    Int            = 11,
  txnIdBits:     Int            = 12,
  dbidBits:      Int            = 12,
  dataBits:      Int            = 256,
  dataIdBits:    Int            = 2,
  reqOpcodeBits: Int            = 7,
  rspOpcodeBits: Int            = 5,
  datOpcodeBits: Int            = 4,
  snpOpcodeBits: Int            = 5,
  respErrBits:   Int            = 2,
  respBits:      Int            = 3,
  dataCheck:     Option[String] = Some("oddparity"),
  enablePoison:  Boolean        = true,
  // System Address Map for TXREQ TgtID; unmatched addresses use homeNodeId.
  sam:           Seq[SamEntry]  = Seq.empty,
) {
  require(dataBits == 64 || dataBits == 128 || dataBits == 256 || dataBits == 512)
  Sam.check(sam, addrBits, nodeIdBits)
  val snoopAddrBits: Int  = addrBits - 3
  val dataCheckBits: Int  = dataBits / 8
  val poisonBits: Int     = dataBits / 64
  val byteEnableBits: Int = dataBits / 8
}

object DownstreamOpcode {
  val ReadNoSnp          = chi.Opcode.ReadNoSnp
  val ReadUnique         = chi.Opcode.ReadUnique
  val MakeUnique         = chi.Opcode.MakeUnique
  val Evict              = chi.Opcode.Evict
  val WriteEvictFull     = chi.Opcode.WriteEvictFull
  val WriteCleanFull     = chi.Opcode.WriteCleanFull
  val WriteUniquePtl     = chi.Opcode.WriteUniquePtl
  val WriteUniqueFull    = chi.Opcode.WriteUniqueFull
  val WriteBackPtl       = chi.Opcode.WriteBackPtl
  val WriteBackFull      = chi.Opcode.WriteBackFull
  val WriteEvictOrEvict  = chi.Opcode.WriteEvictOrEvict
  val WriteNoSnpPtl      = chi.Opcode.WriteNoSnpPtl
  val WriteNoSnpFull     = chi.Opcode.WriteNoSnpFull
  val ReadNotSharedDirty = chi.Opcode.ReadNotSharedDirty
  // Compatibility names share the canonical downstream E.b definitions.
  val MakeInvalid        = chi.Opcode.MakeInvalid
  val CleanShared        = chi.Opcode.CleanShared
  val CleanInvalid       = chi.Opcode.CleanInvalid
}

object DownstreamResponseOpcode {
  val SnpResp      = chi.Opcode.SnpResp
  val CompAck      = chi.Opcode.CompAck
  val RetryAck     = chi.Opcode.RetryAck
  val Comp         = chi.Opcode.Comp
  val CompDBIDResp = chi.Opcode.CompDBIDResp
  val DBIDResp     = chi.Opcode.DBIDResp
  val PCrdGrant    = chi.Opcode.PCrdGrant
  val ReadReceipt  = chi.Opcode.ReadReceipt
  val SnpRespFwded = chi.Opcode.SnpRespFwded
  // Completion half of a separated response on the RSP channel.
  val RespSepData  = chi.Opcode.RespSepData
  // E.b ordered DBID response.
  val DBIDRespOrd  = chi.Opcode.DBIDRespOrd
}

object DownstreamDataOpcode {
  val SnpRespData       = chi.Opcode.SnpRespData
  val CopyBackWrData    = chi.Opcode.CopyBackWrData
  val NonCopyBackWrData = chi.Opcode.NonCopyBackWrData
  val CompData          = chi.Opcode.CompData
  val SnpRespDataPtl    = chi.Opcode.SnpRespDataPtl
  val SnpRespDataFwded  = chi.Opcode.SnpRespDataFwded
  val WriteDataCancel   = chi.Opcode.WriteDataCancel
  // Data half of a separated response on the DAT channel.
  val DataSepResp       = chi.Opcode.DataSepResp
}

object DownstreamSnoopOpcode {
  val SnpShared            = chi.Opcode.SnpShared
  val SnpClean             = chi.Opcode.SnpClean
  val SnpOnce              = chi.Opcode.SnpOnce
  val SnpNotSharedDirty    = chi.Opcode.SnpNotSharedDirty
  val SnpUniqueStash       = chi.Opcode.SnpUniqueStash
  val SnpMakeInvalidStash  = chi.Opcode.SnpMakeInvalidStash
  val SnpUnique            = chi.Opcode.SnpUnique
  val SnpCleanShared       = chi.Opcode.SnpCleanShared
  val SnpCleanInvalid      = chi.Opcode.SnpCleanInvalid
  val SnpMakeInvalid       = chi.Opcode.SnpMakeInvalid
  val SnpStashUnique       = chi.Opcode.SnpStashUnique
  val SnpStashShared       = chi.Opcode.SnpStashShared
  val SnpQuery             = chi.Opcode.SnpQuery
  val SnpDVMOp             = chi.Opcode.SnpDVMOp
  val SnpSharedFwd         = chi.Opcode.SnpSharedFwd
  val SnpCleanFwd          = chi.Opcode.SnpCleanFwd
  val SnpOnceFwd           = chi.Opcode.SnpOnceFwd
  val SnpNotSharedDirtyFwd = chi.Opcode.SnpNotSharedDirtyFwd
  val SnpPreferUnique      = chi.Opcode.SnpPreferUnique
  val SnpPreferUniqueFwd   = chi.Opcode.SnpPreferUniqueFwd
  val SnpUniqueFwd         = chi.Opcode.SnpUniqueFwd
}
