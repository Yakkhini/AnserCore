// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.icache

import chisel3._

trait ICacheHelper {
  this: HasICacheParameters =>

  def getTagBankIndex(setIdx: UInt): UInt = {
    require(setIdx.getWidth == SetIdxWidth)
    setIdx(TagBankIdxWidth - 1, 0)
  }

  def getTag(pAddr: UInt): UInt = {
    require(pAddr.getWidth == paddrWidth)
    pAddr(paddrWidth - 1, paddrWidth - TagWidth)
  }

  def getSetIndex(vAddr: UInt): UInt = {
    require(vAddr.getWidth == vaddrWidth)
    vAddr(SetIdxWidth + OffsetWidth - 1, OffsetWidth)
  }

  def getTagRowIndex(setIdx: UInt): UInt = {
    require(setIdx.getWidth == SetIdxWidth)
    setIdx(SetIdxWidth - 1, TagBankIdxWidth)
  }
}
