// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem

import chisel3._

import ansercore.cache.dcache.{DCache, HasDCacheParameters}

/** Handle memory instructions and manage interface to memory system
  *
  * ==Submodules==
  *
  *   - [[LoadUnit]]: Unit to handle load instructions
  *   - [[LoadQueue]]: Unified load queue (currently handling load replay and MSHR wakeup only)
  *   - [[DCache]]: L1 VIPT data cache with Compact-CHI L2 interface
  *   - Store Unit: Unit to handle store instructions (TODO)
  *
  * ==Interface==
  *
  * See [[MemBlockIO]].
  */
class MemBlock extends MemModule with HasDCacheParameters {
  val io = IO(new MemBlockIO)

  // TODO: Configure number of load pipelines and store pipelines globally
  val loadUnits = Seq.fill(LoadPipelineWidth)(Module(new LoadUnit))
  val loadQueue = Module(new LoadQueue)
  val dcache    = Module(new DCache)

  for (i <- 0 until LoadPipelineWidth) {
    loadUnits(i).io.issue     <> io.loadIssue(i)
    loadUnits(i).io.replayDeq <> loadQueue.io.replayDeq(i)

    loadUnits(i).io.wb        <> io.loadWB(i)
    loadUnits(i).io.replayEnq <> loadQueue.io.replayEnq(i)

    loadUnits(i).io.dtlb   <> io.dtlb(i)
    loadUnits(i).io.dcache <> dcache.io.load(i)
  }

  loadQueue.io.refillWakeup <> dcache.io.refillWakeup
  loadQueue.io.loadReplay   <> dcache.io.loadReplay

  io.l2 <> dcache.io.l2

  // Tie off unimplemented DCache clients (StoreBuffer, Atomics, CMO, WFI, MSHR forward read)
  dcache.io.store.req.valid                := false.B
  dcache.io.store.req.bits                 := 0.U.asTypeOf(chiselTypeOf(dcache.io.store.req.bits))
  dcache.io.store.main_pipe_hit_resp.ready := true.B
  dcache.io.store.refill_hit_resp.ready    := true.B
  dcache.io.store.replay_resp.ready        := true.B

  dcache.io.atomics.req.valid  := false.B
  dcache.io.atomics.req.bits   := 0.U.asTypeOf(chiselTypeOf(dcache.io.atomics.req.bits))
  dcache.io.atomics.resp.ready := true.B

  dcache.io.cmoReq.valid  := false.B
  dcache.io.cmoReq.bits   := 0.U.asTypeOf(chiselTypeOf(dcache.io.cmoReq.bits))
  dcache.io.cmoResp.ready := true.B

  dcache.io.wfi.req := false.B

  dcache.io.forwardMshr.id   := 0.U
  dcache.io.forwardMshr.half := false.B
}
