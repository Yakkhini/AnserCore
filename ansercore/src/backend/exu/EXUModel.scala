// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu

import chisel3._

/** Static evaluator selection. Fixed latency always comes from IssueParams. */
sealed trait EXUModel {
  private[exu] def cycles(kind: String): Int = 1
}
object EXUModel       {
  def parse(args: Seq[String]): EXUModel = args.toList match {
    case Nil | List("stub")     => Stub
    case List("dpi")            => DPI()
    case List("dpi", div, fdiv) => DPI(div.toInt, fdiv.toInt)
    case _                      => throw new IllegalArgumentException("expected stub or dpi [divCycles fdivCycles]")
  }

  case object Stub                                              extends EXUModel
  final case class DPI(divCycles: Int = 1, fdivCycles: Int = 1) extends EXUModel {
    require(divCycles >= 1 && fdivCycles >= 1, "uncertain execution requires at least one cycle")
    override private[exu] def cycles(kind: String): Int = kind match {
      case ExecKind.DIV  => divCycles
      case ExecKind.FDIV => fdivCycles
      case _             => throw new IllegalArgumentException(s"unsupported DPI holding slot: $kind")
    }
  }
}

final private[exu] case class FUValue(data: UInt, taken: Bool, target: UInt, flags: UInt)
