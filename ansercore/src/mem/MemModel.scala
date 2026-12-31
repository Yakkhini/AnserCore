// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem

import ansercore.backend.BackendMemIO
import ansercore.backend.Bundles.BundleParams
import ansercore.mem.softMem.{SoftMem, SoftMemParams}
import chisel3._

/** Backend-facing contract shared by simulation and future RTL memory blocks. */
abstract class MemBlock(val params: BundleParams) extends Module {
  val io = IO(new Bundle {
    val mem = Flipped(new BackendMemIO(params))
  })
}

/** Elaboration-time selection owned by the core composition, not the backend. */
sealed trait MemModel {
  def external:                          Boolean
  def instantiate(params: BundleParams): Option[MemBlock]
}

object MemModel {
  final case class SoftMemDpi(config: SoftMemParams = SoftMemParams()) extends MemModel {
    override val external                                            = false
    override def instantiate(params: BundleParams): Option[MemBlock] = Some(Module(new SoftMem(params, config)))
  }

  /** Expose the backend protocol for test drivers without instantiating a memory block. */
  case object ExternalTest extends MemModel {
    override val external                                            = true
    override def instantiate(params: BundleParams): Option[MemBlock] = None
  }

  def parse(value: String): MemModel = value match {
    case "softmem"       => SoftMemDpi()
    case "external-test" => ExternalTest
    case _               =>
      throw new IllegalArgumentException(s"unsupported memory model '$value'; expected softmem or external-test")
  }
}
