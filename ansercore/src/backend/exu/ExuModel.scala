// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu

import chisel3._

/** Static evaluator selection. Fixed latency always comes from IssueParams. */
sealed trait ExuModel {
  private[exu] def cycles(kind: String): Int = 1
}
object ExuModel       {
  def parse(args: Seq[String]): ExuModel = args.toList match {
    case Nil | List("stub")     => Stub
    case List("dpi")            => Dpi()
    case List("dpi", div, fdiv) => Dpi(div.toInt, fdiv.toInt)
    case _                      => throw new IllegalArgumentException("expected stub or dpi [divCycles fdivCycles]")
  }

  case object Stub                                              extends ExuModel
  final case class Dpi(divCycles: Int = 1, fdivCycles: Int = 1) extends ExuModel {
    require(divCycles >= 1 && fdivCycles >= 1, "uncertain execution requires at least one cycle")
    override private[exu] def cycles(kind: String): Int = kind match {
      case ExecKind.div  => divCycles
      case ExecKind.fdiv => fdivCycles
      case _             => throw new IllegalArgumentException(s"unsupported DPI holding slot: $kind")
    }
  }
}

final private[exu] case class FuValue(data: UInt, taken: Bool, target: UInt, flags: UInt)
