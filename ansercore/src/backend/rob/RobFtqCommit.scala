// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.frontend.ftq.FTQPosition
import ansercore.{BackendFetchAction, BackendRedirect}

/** Preserve FTQ ownership until a precise redirect has actually reached the frontend. */
class RobFtqCommit extends Module {
  val io             = IO(new Bundle {
    val retired  = Input(Valid(new FTQPosition))
    val defer    = Input(Bool())
    val redirect = Input(Valid(new BackendRedirect))
    val commit   = Output(Valid(new FTQPosition))
  })
  val lastRetired    = RegInit(0.U.asTypeOf(io.retired))
  val deferred       = RegInit(0.U.asTypeOf(io.retired))
  val releasePending = RegInit(0.U.asTypeOf(io.retired))
  val ordinary       = io.retired.valid && !io.defer
  // A new cumulative watermark subsumes an older pending release. Redirects must
  // update the frontend's block end before that watermark can be interpreted.
  io.commit.valid := !io.redirect.valid && (ordinary || releasePending.valid)
  io.commit.bits  := Mux(ordinary, io.retired.bits, releasePending.bits)
  when(io.commit.valid)(releasePending.valid := false.B)
  when(io.retired.valid) {
    lastRetired := io.retired
    assert(!io.redirect.valid, "retirement must stop during redirect broadcast")
    when(io.defer) {
      assert(!deferred.valid, "only one precise commit watermark may be outstanding")
      deferred := io.retired
    }
  }
  val replayPrefix = (io.redirect.bits.fetchAction === BackendFetchAction.replayInst) && lastRetired.valid &&
    lastRetired.bits.ptr === io.redirect.bits.redirectPosition.ptr &&
    lastRetired.bits.offset < io.redirect.bits.redirectPosition.offset
  when(io.redirect.valid) {
    when(deferred.valid || replayPrefix) {
      releasePending.valid := true.B
      releasePending.bits  := Mux(deferred.valid, deferred.bits, lastRetired.bits)
    }
    deferred.valid := false.B
  }
}
