// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mmu.pma

import chisel3._
import chisel3.util._

import ansercore.mmu.MMUBundle

class PMAResp extends MMUBundle {
  val allowLoad  = Bool()
  val allowStore = Bool()
  val allowFetch = Bool()
  val cacheable  = Bool()
  val memory     = Bool()
}

class PMAQueryIO extends MMUBundle {
  val pAddr = Output(UInt(paddrWidth.W))
  val resp  = Input(new PMAResp)
}
