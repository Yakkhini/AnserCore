// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.probequeue

import chisel3._
import chisel3.util._
import anserl2.compactchi._

import ansercore.Parameters
import ansercore.cache.dcache.DCacheBundle
import ansercore.cache.dcache.mainpipe.{MainPipeProbeResp, MainPipeReq}
import ansercore.cache.dcache.missqueue.MissSnoopHold

object ProbeState {
  val idle     = 0.U(2.W)
  val waitSend = 1.U(2.W)
  val held     = 2.U(2.W)
}

class ProbeEntry(implicit p: Parameters) extends DCacheBundle {
  val state    = UInt(2.W)
  val addr     = UInt(PAddrBits.W)
  val tagAlias = UInt(chi.tagAliasBits.W)
  val opcode   = UInt(chi.snpOpcodeBits.W)
  val snpTxnId = UInt(chi.txnIdBits.W)
}

class ProbeWFI(implicit p: Parameters) extends DCacheBundle {
  val req  = Input(Bool())
  // All 16 entries and the output latch are empty. The top level separately checks MainPipe S1-S3.
  val safe = Output(Bool())
}

class ProbeQueueIO(implicit p: Parameters) extends DCacheBundle {
  val rxSnp           = Flipped(DecoupledIO(new CompactCHISnpFlit(chi)))
  val pipeReq         = DecoupledIO(new MainPipeReq)
  // Acknowledge S3 completion without modifying the queue. S0 already released the entry.
  val probeResp       = Flipped(DecoupledIO(new MainPipeProbeResp))
  // MainPipe's lrscBlockedBlock is line-aligned and valid while the reservation counter exceeds 8.
  val lrscLockedBlock = Input(Valid(UInt(PAddrBits.W)))
  // Block all snoops to MainPipe on updateResvSet and the following cycle.
  val updateResvSet   = Input(Bool())
  // MissQueue already holds the data. Delay snoops matching both the address and alias.
  val missHold        = Input(Vec(NumMissEntries, Valid(new MissSnoopHold)))
  // A queued SnpMakeInvalid lets MissQueue suppress installation early.
  val dropLine        = Output(Vec(NumProbeEntries, Valid(new MissSnoopHold)))
  val wfi             = new ProbeWFI
}
