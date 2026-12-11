// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mmu.pmp

import ansercore.mmu.MMUBundle
import chisel3._

abstract class PmpBundle extends MMUBundle

class PMPResp extends PmpBundle {
  val allowFetch = Bool()
  val allowStore = Bool()
  val allowLoad  = Bool()
}

// The MMU supplies the effective privilege for this requester.
class PMPQueryIO extends PmpBundle {
  val pAddr = Output(UInt(paddrWidth.W))
  val resp  = Input(new PMPResp)
}
