/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._

import chisel3._
import chisel3.util._

/** Downstream CHI E.b Snoop state and response rules. */
object DownstreamSnoopTable {
  val RespI                                               = CompactCHIResp.I
  val RespSC                                              = CompactCHIResp.SC
  val RespUC                                              = CompactCHIResp.UC
  val RespDirty                                           = CompactCHIResp.UC_PD // UC/UD with PassDirty
  private def baseState(state: CacheState.Type): UInt     =
    Mux(state === CacheState.UD, CompactCHIResp.UC(1, 0), state.asUInt)
  private def oneOf(op: UInt, ops: UInt*): Bool           = ops.map(op === _).reduce(_ || _)
  def isFwded(op: UInt): Bool                             = oneOf(
    op,
    DownstreamSnoopOpcode.SnpSharedFwd,
    DownstreamSnoopOpcode.SnpCleanFwd,
    DownstreamSnoopOpcode.SnpOnceFwd,
    DownstreamSnoopOpcode.SnpNotSharedDirtyFwd,
    DownstreamSnoopOpcode.SnpUniqueFwd,
    DownstreamSnoopOpcode.SnpPreferUniqueFwd,
  )
  def isToShared(op: UInt): Bool                          = oneOf(
    op,
    DownstreamSnoopOpcode.SnpShared,
    DownstreamSnoopOpcode.SnpClean,
    DownstreamSnoopOpcode.SnpNotSharedDirty,
    DownstreamSnoopOpcode.SnpSharedFwd,
    DownstreamSnoopOpcode.SnpCleanFwd,
    DownstreamSnoopOpcode.SnpNotSharedDirtyFwd,
  )
  def isOnce(op:        UInt): Bool                       = oneOf(op, DownstreamSnoopOpcode.SnpOnce, DownstreamSnoopOpcode.SnpOnceFwd)
  def isStash(op:       UInt): Bool                       = oneOf(op, DownstreamSnoopOpcode.SnpStashShared, DownstreamSnoopOpcode.SnpStashUnique)
  def invalidates(op: UInt, state: CacheState.Type): Bool = oneOf(
    op,
    DownstreamSnoopOpcode.SnpUnique,
    DownstreamSnoopOpcode.SnpUniqueFwd,
    DownstreamSnoopOpcode.SnpPreferUnique,
    DownstreamSnoopOpcode.SnpPreferUniqueFwd,
    DownstreamSnoopOpcode.SnpUniqueStash,
    DownstreamSnoopOpcode.SnpCleanInvalid,
    DownstreamSnoopOpcode.SnpMakeInvalid,
    DownstreamSnoopOpcode.SnpMakeInvalidStash,
  )

  /** Map a downstream CHI Snoop onto the Compact CHI invalid/shared/clean set. */
  def reverseSnoop(op: UInt, state: CacheState.Type): UInt = {
    val discard = oneOf(op, DownstreamSnoopOpcode.SnpMakeInvalid, DownstreamSnoopOpcode.SnpMakeInvalidStash)
    Mux(
      discard,
      CompactCHIOpcode.Snp.SnpMakeInvalid,
      Mux(
        invalidates(op, state),
        CompactCHIOpcode.Snp.SnpToInvalid,
        Mux(isToShared(op), CompactCHIOpcode.Snp.SnpToShared, CompactCHIOpcode.Snp.SnpToClean),
      ),
    )
  }

  def finalState(op: UInt, state: CacheState.Type, nested: Bool = false.B, toClean: Bool = false.B): CacheState.Type = {
    val result = WireDefault(state)
    when(state === CacheState.I || invalidates(op, state))(result := CacheState.I)
      .elsewhen(isToShared(op))(result := Mux(nested && !toClean, CacheState.I, CacheState.SC))
      .elsewhen(isOnce(op) && nested) {
        result := Mux(!toClean, CacheState.I, Mux(state === CacheState.UD, CacheState.SC, state))
      }
      .elsewhen(op === DownstreamSnoopOpcode.SnpCleanShared) {
        result := Mux(state === CacheState.SC, CacheState.SC, CacheState.UC)
      }
    result
  }

  def dataReturned(op: UInt, hit: Bool, state: CacheState.Type, retToSrc: Bool, nested: Bool = false.B): Bool       = {
    val never = oneOf(
      op,
      DownstreamSnoopOpcode.SnpMakeInvalid,
      DownstreamSnoopOpcode.SnpMakeInvalidStash,
      DownstreamSnoopOpcode.SnpStashShared,
      DownstreamSnoopOpcode.SnpStashUnique,
      DownstreamSnoopOpcode.SnpQuery,
      DownstreamSnoopOpcode.SnpUniqueFwd,
      DownstreamSnoopOpcode.SnpPreferUniqueFwd,
    ) ||
      op === DownstreamSnoopOpcode.SnpOnceFwd && !nested
    val once  = op === DownstreamSnoopOpcode.SnpOnce && state === CacheState.UC ||
      op === DownstreamSnoopOpcode.SnpOnceFwd && nested && state === CacheState.UD
    val ret   = retToSrc && (isFwded(op) || state === CacheState.SC &&
      (isToShared(op) || oneOf(
        op,
        DownstreamSnoopOpcode.SnpOnce,
        DownstreamSnoopOpcode.SnpUnique,
        DownstreamSnoopOpcode.SnpPreferUnique,
      )))
    hit && state =/= CacheState.I && !never && (state === CacheState.UD || once || ret)
  }
  def response(
    op:       UInt,
    hit:      Bool,
    state:    CacheState.Type,
    retToSrc: Bool,
    nested:   Bool = false.B,
    toClean:  Bool = false.B,
  ): UInt                                                                                                           = {
    val local     = finalState(op, state, nested, toClean)
    val passDirty = dataReturned(op, hit, state, retToSrc, nested) && state === CacheState.UD &&
      (op =/= DownstreamSnoopOpcode.SnpOnce || nested) && !isStash(op) &&
      op =/= DownstreamSnoopOpcode.SnpQuery
    Mux(hit, Cat(passDirty, baseState(local)), 0.U(3.W))
  }
  def fwdState(op: UInt, hit: Bool, state: CacheState.Type, nested: Bool = false.B, toClean: Bool = false.B): UInt  = {
    val sharedFwd = isFwded(op) && isToShared(op)
    val uniqueFwd = oneOf(op, DownstreamSnoopOpcode.SnpUniqueFwd, DownstreamSnoopOpcode.SnpPreferUniqueFwd)
    Mux(
      !hit || state === CacheState.I,
      0.U,
      Mux(
        sharedFwd,
        Mux(nested && !toClean, CompactCHIResp.I, CompactCHIResp.SC),
        Mux(uniqueFwd, Mux(state === CacheState.UD, CompactCHIResp.UC_PD, CompactCHIResp.UC), CompactCHIResp.I),
      ),
    )
  }
  def dctRequired(op: UInt, hit: Bool): Bool                                                                        = isFwded(op) && hit
  def metaWrite(op: UInt, hit: Bool, state: CacheState.Type, nested: Bool = false.B, toClean: Bool = false.B): Bool =
    hit && state =/= CacheState.I &&
      !isStash(op) && op =/= DownstreamSnoopOpcode.SnpQuery &&
      (!isOnce(op) || nested && toClean && state === CacheState.UD)
  def retToSrcIllegal(op: UInt): Bool                                                                               = oneOf(
    op,
    DownstreamSnoopOpcode.SnpQuery,
    DownstreamSnoopOpcode.SnpUniqueStash,
    DownstreamSnoopOpcode.SnpMakeInvalidStash,
    DownstreamSnoopOpcode.SnpStashShared,
    DownstreamSnoopOpcode.SnpStashUnique,
    DownstreamSnoopOpcode.SnpCleanShared,
    DownstreamSnoopOpcode.SnpCleanInvalid,
    DownstreamSnoopOpcode.SnpMakeInvalid,
    DownstreamSnoopOpcode.SnpOnceFwd,
    DownstreamSnoopOpcode.SnpUniqueFwd,
  )
}
