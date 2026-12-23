/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package ansercore

import chisel3._
import chisel3.experimental.dataview._

import circt.stage.ChiselStage
import ansercore.sim.probe.Probe

class AnserCore extends Module {
  val io = IO(new Bundle {
    val in  = Input(UInt(32.W))
    val out = Output(UInt(32.W))
  })

  io.out := io.in + 1.U
}

object Main extends App {
  println("Generating the AnserCore hardware design...")

  val hybrid = args.contains("--soft-backend")
  val rtl    = if (hybrid) "out/soc" else "out/verilog"
  Probe.emit(rtl) {
    ChiselStage.emitSystemVerilogFile(
      gen         = if (hybrid) new soc.SoC else new AnserCore(),
      args        = Array("--target-dir", rtl),
      firtoolOpts = Array(
        "-preserve-aggregate=1d-vec",
        "-disable-layers=Verification",
      ),
    )
  }

  ChiselStage.emitSystemVerilogFile(
    gen         = new AnserCore(),
    args        = Array("--target-dir", "out/sta"),
    firtoolOpts = Array(
      "--lowering-options=disallowLocalVariables,disallowExpressionInliningInPorts,disallowPackedArrays",
      "-disable-layers=Verification",
    ),
  )

}
