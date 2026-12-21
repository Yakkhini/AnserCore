// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.wpu

import chisel3._
import chisel3.util._

import ansercore.Parameters
import ansercore.cache.dcache.{DCacheBundle, ReplayCarry}

class WPUBaseReq(implicit p: Parameters) extends DCacheBundle {
  val vaddr = UInt(VAddrBits.W)
}

class WPUReplayedReq(nWays: Int)(implicit p: Parameters) extends WPUBaseReq {
  val replayCarry = new ReplayCarry(nWays)
}

class WPUResp(nWays: Int)(implicit p: Parameters) extends DCacheBundle {
  val s0PredWayEn = UInt(nWays.W)
}

class WPUUpdate(nWays: Int)(implicit p: Parameters) extends DCacheBundle {
  val vaddr       = UInt(VAddrBits.W)
  val s1RealWayEn = UInt(nWays.W)
}

class WPUUpdateLookup(nWays: Int)(implicit p: Parameters) extends WPUUpdate(nWays) {
  val s1PredWayEn = UInt(nWays.W)
}

class ConflictPredictIO(nWays: Int)(implicit p: Parameters) extends DCacheBundle {
  // pred
  val s0Vaddr = Input(UInt(VAddrBits.W))
  // update
  val s1Vaddr = Input(UInt(VAddrBits.W))
  val s1DMHit = Input(Bool())
}

class WPUBaseIO(nWays: Int, nPorts: Int)(implicit p: Parameters) extends DCacheBundle {
  val req          = Vec(nPorts, Flipped(Decoupled(new WPUReplayedReq(nWays))))
  val resp         = Vec(nPorts, ValidIO(new WPUResp(nWays)))
  val lookupUpdate = Vec(nPorts, Flipped(ValidIO(new WPUUpdateLookup(nWays))))
  val cfpred       = Vec(nPorts, new ConflictPredictIO(nWays))
}

class WPUIO(nWays: Int, nPorts: Int)(implicit p: Parameters) extends WPUBaseIO(nWays, nPorts) {
  val tagWriteUpdate = Flipped(ValidIO(new WPUUpdate(nWays)))
}

class WPU(nPorts: Int = 1)(implicit p: Parameters) {}
