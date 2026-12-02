/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import anserl2.compactchi._

import chisel3._
import chisel3.util._

class CCHIRXDAT(c: CompactCHIParams, p: CacheParams) extends Module {
  val io = IO(new Bundle {
    val dat      = Flipped(Decoupled(new CompactCHIUpDatFlit(c)))
    val dataResp = Output(Valid(new CCHIDataResp(c)))
  })

  io.dat.ready              := true.B
  io.dataResp.valid         := io.dat.valid && io.dat.ready
  io.dataResp.bits.traceTag := io.dat.bits.traceTag
  io.dataResp.bits.srcID    := io.dat.bits.srcID
  io.dataResp.bits.txnID    := io.dat.bits.txnID
  io.dataResp.bits.opcode   := io.dat.bits.opcode
  io.dataResp.bits.dataID   := io.dat.bits.dataID
  io.dataResp.bits.data     := io.dat.bits.data
  io.dataResp.bits.respErr  := io.dat.bits.respErr
  io.dataResp.bits.resp     := io.dat.bits.resp

  val idInRange   = io.dat.bits.txnID < p.wbbEntries.U
  val dataIdValid = io.dat.bits.dataID < p.beatCount.U
  assert(!io.dat.valid || idInRange, "upstream DAT TxnID exceeds WriteBackBuffer")
  assert(!io.dat.valid || dataIdValid, "invalid Compact CHI DAT DataID")

  val supported = io.dat.bits.opcode === CompactCHIOpcode.Dat.NonCopyBackWrData ||
    io.dat.bits.opcode === CompactCHIOpcode.Dat.CopyBackWrData ||
    io.dat.bits.opcode === CompactCHIOpcode.Dat.SnpRespData
  assert(!io.dat.valid || supported, "unsupported upstream DAT opcode")
}
