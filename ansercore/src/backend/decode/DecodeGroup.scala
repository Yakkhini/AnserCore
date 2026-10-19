// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Combinational scalar decode group for RVB23.
 *
 * This module only expands instructions and runs the decode tables. T1 holding,
 * fusion patching, RAT early reads and trap reporting live in the Backend, which
 * owns the decode-to-rename boundary.
 */
package ansercore.backend.decode

import ansercore.frontend.ifu.ibuffer.InstPacket

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles.{BundleParams, DecodedInst}
import ansercore.backend.exu.csr.CsrDecodeState

/** Pure combinational decode group: one DecodeUnit per rename lane. */
class DecodeGroupIO(val params: BundleParams = BundleParams()) extends Bundle {
  val fromCsr = Input(new CsrDecodeState)

  /** Group transaction accepted by the Backend T1 register. */
  val accept = Input(Bool())

  val in  = Vec(params.renameWidth, Flipped(Decoupled(new InstPacket)))
  val out = Vec(params.renameWidth, Output(new DecodedInst(params)))
}

class DecodeGroup(val params: BundleParams = BundleParams()) extends Module {
  val width = params.renameWidth
  require(width >= 1, "decode group needs at least one lane")
  require(params.numSrc >= 3, "RVB23 FMA needs three source slots")

  val io       = IO(new DecodeGroupIO(params))
  val decoders = Seq.fill(width)(Module(new DecodeUnit(params)))

  decoders.zipWithIndex.foreach { case (decoder, lane) =>
    when(io.in(lane).valid) {
      assert(
        io.in(lane).bits.endOffset < ansercore.backend.BackendParameters.fetchBlockNumSlots.U,
        "instruction end is outside the fetch block",
      )
    }
    decoder.io.enq.ctrlFlow := io.in(lane).bits
    decoder.io.enq.fromCsr  := io.fromCsr
    io.out(lane)            := decoder.io.deq.decodedInst
    io.in(lane).ready       := io.accept
  }
}
