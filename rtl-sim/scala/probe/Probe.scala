// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.sim.probe

import chisel3._
import chisel3.util.circt.dpi.RawClockedVoidFunctionCall

import scala.collection.mutable
import scala.util.DynamicVariable

/** Sample existing signals on enabled rising edges outside reset.
  *
  * Use `Probe("Branch", info, enable = valid)` in RTL. Include `probes.hpp` in rtl-sim/dpi_c and implement
  * `void probe::on(DPIContext &dpi, const Branch &sample)`. The name identifies the C++ type, not the sampling site.
  *
  * Bool and UInt leaves are named by their path (e.g. lanes_0_pc), or value for a scalar. Use C++ identifiers. Only
  * simulation elaboration inside `emit` adds calls.
  */
object Probe {
  private type Schemas = mutable.LinkedHashMap[String, Dpi.Schema]
  private val active = new DynamicVariable[Option[Schemas]](None)

  // Scope schemas to one top, even when simulation and synthesis share a JVM.
  def emit(targetDir: String)(generate: => Unit): Unit = {
    val schemas = mutable.LinkedHashMap.empty[String, Dpi.Schema]
    active.withValue(Some(schemas))(generate)
    Dpi.write(targetDir, schemas.values.toSeq)
  }

  def apply(name: String, data: => Data, enable: => Bool = true.B): Unit = active.value.foreach { schemas =>
    require(name.matches("[A-Z][A-Za-z0-9_]*"), s"expected a C++ type name for probe: $name")
    val (fields, signals) = flatten(data, "").unzip
    require(fields.nonEmpty && fields.map(_.name).distinct.size == fields.size, s"empty or duplicate fields in $name")
    // CIRCT guards DPI declarations with upper-case preprocessor names.
    val key               = name.toUpperCase(java.util.Locale.ROOT)
    val schema            = Dpi.Schema(name, fields)
    require(schemas.getOrElseUpdate(key, schema) == schema, s"conflicting probe definitions: $name")
    RawClockedVoidFunctionCall(s"probe_$name", Some(fields.map(f => s"in_${f.name}")))(
      Module.clock,
      enable && !Module.reset.asBool,
      signals: _*
    )
  }

  // Nested paths use underscores. Split wide buses into little-endian 64-bit chunks.
  private def flatten(data: Data, path: String): Seq[(Dpi.Field, UInt)] = data match {
    case record: Record =>
      record.elements.toSeq.reverse.flatMap { case (name, child) =>
        flatten(child, if (path.isEmpty) name else s"${path}_$name")
      }
    case vec: Vec[_]    =>
      val name = if (path.isEmpty) "value" else path
      vec.zipWithIndex.flatMap { case (child, i) => flatten(child, s"${name}_$i") }.toSeq
    case value: UInt    =>
      val name  = if (path.isEmpty) "value" else path
      require(value.isWidthKnown && value.getWidth > 0, s"expected a known positive width for $name")
      val width = value.getWidth
      (0 until width by 64).map { low =>
        val bits  = math.min(64, width - low)
        val field = Dpi.Field(if (width <= 64) name else s"${name}_${low / 64}", bits)
        val chunk = if (width <= 64) value else value(low + bits - 1, low)
        field -> chunk.pad(field.dpiWidth)
      }
    case _              => throw new IllegalArgumentException(s"unsupported probe field $path: $data")
  }
}
