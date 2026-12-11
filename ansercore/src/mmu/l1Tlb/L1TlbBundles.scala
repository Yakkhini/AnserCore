// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mmu.l1Tlb

import ansercore.mmu.MMUBundle
import chisel3._
import chisel3.util.Valid

abstract class L1TlbBundle extends MMUBundle

abstract class L1TlbReq extends L1TlbBundle {
  val vpn = UInt(vpnWidth.W)
}

abstract class L1TlbResp extends L1TlbBundle {
  val ppn         = UInt(ppnWidth.W)
  val hit         = Bool()
  val pageFault   = Bool()
  val accessFault = Bool()
}

class ITlbReq extends L1TlbReq

class ITLBResp extends L1TlbResp

// A valid request updates the response on the next cycle. Idle cycles hold the response.
class TLBAccessIO[Req <: L1TlbReq, Resp <: L1TlbResp](reqType: Req, respType: Resp) extends L1TlbBundle {
  val req  = Valid(reqType)
  val resp = Input(respType)
}
