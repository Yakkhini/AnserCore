// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem.softMem

import ansercore.backend.Bundles.BundleParams
import chisel3.RawModule
import circt.stage.ChiselStage
import java.nio.file.{Files, Paths}

object SoftMemMain extends App {
  val target                 = Paths.get(args.headOption.getOrElse("out/softMem/rtl"))
  val params                 = BundleParams()
  Files.createDirectories(target)
  private val layout         = new SoftMemDpiLayout(params)
  Files.writeString(target.resolve("softmem_layout.hpp"), layout.header)
  private def top: RawModule = args.lift(1).getOrElse("SoftMem") match {
    case "SoftMem" => new SoftMem(params)
    case name      => throw new IllegalArgumentException(s"unknown SoftMem top $name")
  }
  ChiselStage.emitSystemVerilogFile(top, Array("--target-dir", target.toString))
}
