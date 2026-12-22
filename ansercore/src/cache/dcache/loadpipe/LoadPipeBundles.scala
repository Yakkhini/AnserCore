// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache.loadpipe

import chisel3._
import chisel3.util._

import ansercore.Parameters
import ansercore.cache.dcache.{DCacheBundle, DCacheLoadIO, ReplacementAccessBundle}
import ansercore.cache.dcache.array.{
  L1BankedDataReadReqWithMask,
  L1BankedDataReadResult,
  MetaData,
  MetaReadReq,
  TagReadReq,
}
import ansercore.cache.dcache.missqueue.{MissReq, MissResp}

class LoadPipeIO(implicit p: Parameters) extends DCacheBundle {
  val lsu = Flipped(new DCacheLoadIO)

  val metaRead = DecoupledIO(new MetaReadReq)
  val metaResp = Input(Vec(NumWays, new MetaData))

  val tagRead = DecoupledIO(new TagReadReq)
  val tagResp = Input(Vec(NumWays, UInt(TagBits.W)))

  val bankedDataRead = DecoupledIO(new L1BankedDataReadReqWithMask)
  val is128Req       = Output(Bool())
  val bankedDataResp = Input(Vec(LoadResponseBanks, new L1BankedDataReadResult))
  val bankConflict   = Input(Bool())

  val missReq  = DecoupledIO(new MissReq)
  val missResp = Input(new MissResp)

  val wbqConflictCheck = Valid(UInt(PAddrBits.W))
  val wbqBlockMissReq  = Input(Bool())

  // Report hits to the replacement policy. LoadPipe does not select victims.
  val replaceAccess = ValidIO(new ReplacementAccessBundle)

  val disableLoadFastWakeup = Input(Bool())
  // Only upgrades reserve a set. A normal load has no valid reservation index to query in MissQueue.
  val uniqueOccupyValid     = Output(Bool())
  val uniqueOccupySet       = Output(UInt(SetBits.W))
  val uniqueOccupyFail      = Input(Bool())
  val busy                  = Output(Bool())
}
