// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mmu.l1tlb

import ansercore.mmu.MMUBundle
import chisel3._
import chisel3.util.Valid

abstract class L1TLBBundle extends MMUBundle

abstract class L1TLBReq extends L1TLBBundle {
  val vpn = UInt(vpnWidth.W)
}

abstract class L1TLBResp extends L1TLBBundle {
  val ppn         = UInt(ppnWidth.W)
  val hit         = Bool()
  val pageFault   = Bool()
  val accessFault = Bool()
}

class ITLBReq extends L1TLBReq

class ITLBResp extends L1TLBResp

class DTLBReq extends L1TLBReq

class DTLBResp extends L1TLBResp

// A valid request updates the response on the next cycle. Idle cycles hold the response.
class TLBAccessIO[Req <: L1TLBReq, Resp <: L1TLBResp](reqType: Req, respType: Resp) extends L1TLBBundle {
  val req  = Valid(reqType)
  val resp = Input(respType)
}
