// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend

import ansercore.backend.Backend
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.exu.ExuModel
import circt.stage.ChiselStage

object BackendMain extends App {
  val targetDir               = args.headOption.getOrElse("build")
  // Optional second argument selects the retirement-width comparison; Rename/RAB remain four-wide.
  val commitWidth             = args.lift(1).map(_.toInt).getOrElse(BundleParams().commitWidth)
  val enableRegCache          = args.lift(2).map(_.toBoolean).getOrElse(false)
  val enableReadRetryPriority = args.lift(3).map(_.toBoolean).getOrElse(true)
  val exuModel                = ExuModel.parse(args.drop(4).toSeq)
  require(Set(4, 8).contains(commitWidth), "backend retirement configuration must be 4 or 8")
  ChiselStage.emitSystemVerilogFile(
    new Backend(
      BundleParams(
        commitWidth             = commitWidth,
        enableRegCache          = enableRegCache,
        enableReadRetryPriority = enableReadRetryPriority,
      ),
      exuModel = exuModel,
    ),
    Array("--target-dir", targetDir),
  )
}
