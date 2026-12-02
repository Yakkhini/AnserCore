/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import chisel3._
import chisel3.util._

class RefillBuffer(p: CacheParams) extends Module {
  val io = IO(new Bundle {
    val read = Input(Valid(new MSHRBufRead(p)))
    val resp = Output(Valid(new DSBlock(p)))
    val w    = Input(Valid(new MSHRBufWrite(p)))
  })

  val memory       = RegInit(VecInit(Seq.fill(p.mshrCount)(0.U.asTypeOf(new DSBlock(p)))))
  val resp_q       = RegInit(0.U.asTypeOf(new DSBlock(p)))
  val resp_valid_q = RegInit(false.B)

  when(io.w.valid) {
    for (beat <- 0 until p.beatCount) {
      when(io.w.bits.beatMask(beat)) {
        memory(io.w.bits.id).data(beat) := io.w.bits.data.data(beat)
      }
    }
  }
  when(io.read.valid) {
    resp_q := memory(io.read.bits.id)
  }
  resp_valid_q  := io.read.valid
  io.resp.valid := resp_valid_q
  io.resp.bits  := resp_q

  assert(!(io.w.valid && io.w.bits.beatMask === 0.U), "RefillBuffer write has no beat")
}

class WriteBackBuffer(p: CacheParams) extends Module {
  val io = IO(new Bundle {
    val read    = Input(Valid(new WBBRead(p)))
    val resp    = Output(Valid(new DSBlock(p)))
    val wRxDat  = Input(Valid(new WBBWrite(p)))
    val wVictim = Input(Valid(new WBBWrite(p)))
    val wNested = Input(Valid(new WBBWrite(p)))
  })

  val memory       = RegInit(VecInit(Seq.fill(p.wbbEntries)(0.U.asTypeOf(new DSBlock(p)))))
  val resp_q       = RegInit(0.U.asTypeOf(new DSBlock(p)))
  val resp_valid_q = RegInit(false.B)

  for (i <- 0 until p.wbbEntries) {
    val nestedHit       = io.wNested.valid && io.wNested.bits.id === i.U
    val rxDatHit        = io.wRxDat.valid && io.wRxDat.bits.id === i.U
    val victimHit       = io.wVictim.valid && io.wVictim.bits.id === i.U
    val entryWriteValid = nestedHit || rxDatHit || victimHit
    val entryWriteBits  = Wire(new WBBWrite(p))
    entryWriteBits := Mux(nestedHit, io.wNested.bits, Mux(rxDatHit, io.wRxDat.bits, io.wVictim.bits))
    when(entryWriteValid) {
      for (beat <- 0 until p.beatCount) {
        when(entryWriteBits.beatMask(beat)) {
          memory(i).data(beat) := entryWriteBits.data.data(beat)
        }
      }
    }
  }
  when(io.read.valid) {
    resp_q := memory(io.read.bits.id)
  }
  resp_valid_q  := io.read.valid
  io.resp.valid := resp_valid_q
  io.resp.bits  := resp_q

  when(io.wNested.valid && io.wRxDat.valid) {
    assert(io.wNested.bits.id =/= io.wRxDat.bits.id, "WriteBackBuffer nested and RX data collide")
  }
  when(io.wRxDat.valid && io.wVictim.valid) {
    assert(io.wRxDat.bits.id =/= io.wVictim.bits.id, "WriteBackBuffer RX data and victim collide")
  }
  assert(!(io.wNested.valid && io.wNested.bits.beatMask === 0.U), "WriteBackBuffer nested write has no beat")
  assert(!(io.wRxDat.valid && io.wRxDat.bits.beatMask === 0.U), "WriteBackBuffer RX data write has no beat")
  assert(!(io.wVictim.valid && io.wVictim.bits.beatMask === 0.U), "WriteBackBuffer victim write has no beat")
}
