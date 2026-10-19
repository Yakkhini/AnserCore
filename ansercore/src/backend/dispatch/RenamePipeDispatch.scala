// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Rename-to-Dispatch group pipeline (design section 4.2.1), corresponding to XiangShan PipeGroupConnect. Accept a
 * new group only when empty or all output lanes have completed handshakes. Redirect has flush priority. Lane valid
 * bits advance independently under Rename's whole-group canOut contract.
 */
package ansercore.backend.dispatch

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._

class RenamePipeDispatch(val params: BundleParams = BundleParams()) extends Module {
  val width = params.renameWidth

  val io = IO(new Bundle {
    val in         = Vec(width, Flipped(Decoupled(new DynInst(params))))
    val out        = Vec(width, Decoupled(new DynInst(params)))
    val flush      = Input(Bool())
    val outAllFire = Input(Bool())
  })

  val validVec = RegInit(VecInit(Seq.fill(width)(false.B)))
  val dataVec  = Reg(Vec(width, new DynInst(params)))

  val canAcc = io.outAllFire || !validVec.asUInt.orR

  for (i <- 0 until width) {
    validVec(i) := MuxCase(
      validVec(i),
      Seq(
        io.flush                   -> false.B,
        (io.in(i).valid && canAcc) -> true.B,
        io.out(i).ready            -> false.B,
      ),
    )
    when(io.in(i).valid && canAcc) {
      dataVec(i) := io.in(i).bits
    }

    io.in(i).ready  := canAcc
    io.out(i).valid := validVec(i)
    io.out(i).bits  := dataVec(i)
  }
}
