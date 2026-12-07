/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._
import chisel3._
import chisel3.util._

/** Compact CHI request semantics shared by ingress and cache control. */
object CompactChiRequest {
  def supportedByAnserL2(opcode: UInt): Bool = oneOf(
    opcode,
    CompactCHIOpcode.Req.StashShared,
    CompactCHIOpcode.Req.StashUnique,
    CompactCHIOpcode.Req.ReadNoSnp,
    CompactCHIOpcode.Req.ReadOnce,
    CompactCHIOpcode.Req.ReadShared,
    CompactCHIOpcode.Req.WriteNoSnpPtl,
    CompactCHIOpcode.Req.WriteNoSnpFull,
    CompactCHIOpcode.Req.CleanShared,
    CompactCHIOpcode.Req.CleanInvalid,
    CompactCHIOpcode.Req.MakeInvalid,
    CompactCHIOpcode.Req.ReadUnique,
    CompactCHIOpcode.Req.MakeUnique,
  )

  private def oneOf(opcode: UInt, values: UInt*): Bool =
    values.map(opcode === _).reduce(_ || _)

  def isSupported(opcode: UInt): Bool = oneOf(
    opcode,
    CompactCHIOpcode.Req.ReadOnce,
    CompactCHIOpcode.Req.ReadShared,
    CompactCHIOpcode.Req.ReadUnique,
    CompactCHIOpcode.Req.MakeUnique,
    CompactCHIOpcode.Req.CleanShared,
    CompactCHIOpcode.Req.CleanInvalid,
    CompactCHIOpcode.Req.MakeInvalid,
    CompactCHIOpcode.Req.StashShared,
    CompactCHIOpcode.Req.StashUnique,
  )

  def internalOpcode(opcode: UInt): UInt = MuxLookup(opcode, 0.U(4.W))(
    Seq(
      CompactCHIOpcode.Req.ReadOnce     -> InternalOpcode.ReadOnce,
      CompactCHIOpcode.Req.ReadShared   -> InternalOpcode.ReadShared,
      CompactCHIOpcode.Req.ReadUnique   -> InternalOpcode.ReadUnique,
      CompactCHIOpcode.Req.MakeUnique   -> InternalOpcode.MakeUnique,
      CompactCHIOpcode.Req.CleanShared  -> InternalOpcode.CleanShared,
      CompactCHIOpcode.Req.CleanInvalid -> InternalOpcode.CleanInvalid,
      CompactCHIOpcode.Req.MakeInvalid  -> InternalOpcode.MakeInvalid,
      CompactCHIOpcode.Req.StashShared  -> InternalOpcode.StashShared,
      CompactCHIOpcode.Req.StashUnique  -> InternalOpcode.StashUnique,
    )
  )

  def initialTxTarget(opcode: UInt, expCompStash: Bool): UInt =
    MuxLookup(opcode, 0.U(TxTarget.width.W))(
      Seq(
        CompactCHIOpcode.Req.ReadOnce     -> (1 << TxTarget.CchiDat).U(TxTarget.width.W),
        CompactCHIOpcode.Req.ReadShared   -> (1 << TxTarget.CchiDat).U(TxTarget.width.W),
        CompactCHIOpcode.Req.ReadUnique   ->
          ((1 << TxTarget.CchiRsp) | (1 << TxTarget.CchiDat)).U(TxTarget.width.W),
        CompactCHIOpcode.Req.MakeUnique   -> (1 << TxTarget.CchiRsp).U(TxTarget.width.W),
        CompactCHIOpcode.Req.CleanShared  -> (1 << TxTarget.CchiRsp).U(TxTarget.width.W),
        CompactCHIOpcode.Req.CleanInvalid -> (1 << TxTarget.CchiRsp).U(TxTarget.width.W),
        CompactCHIOpcode.Req.MakeInvalid  -> (1 << TxTarget.CchiRsp).U(TxTarget.width.W),
        CompactCHIOpcode.Req.StashShared  ->
          Mux(expCompStash, (1 << TxTarget.CchiRsp).U(TxTarget.width.W), 0.U),
        CompactCHIOpcode.Req.StashUnique  ->
          Mux(expCompStash, (1 << TxTarget.CchiRsp).U(TxTarget.width.W), 0.U),
      )
    )
}

/** AMBA CHI Issue E.b request semantics below the Compact CHI boundary. */
object DownstreamChiRequest {
  def isVictim(opcode: UInt): Bool = opcode === DownstreamOpcode.Evict ||
    opcode === DownstreamOpcode.WriteBackFull ||
    opcode === DownstreamOpcode.WriteCleanFull ||
    opcode === DownstreamOpcode.WriteEvictOrEvict

  def needsCompAck(opcode: UInt): Bool = opcode === DownstreamOpcode.ReadNotSharedDirty ||
    opcode === DownstreamOpcode.ReadUnique ||
    opcode === DownstreamOpcode.MakeUnique ||
    opcode === DownstreamOpcode.WriteEvictOrEvict
}
