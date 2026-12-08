// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore

import ansercore.backend.AnsBackend
import ansercore.backend.Bundles.BundleParams
import circt.stage.ChiselStage

object Main extends App {
  val targetDir               = args.headOption.getOrElse("build")
  // Optional second argument selects the retirement-width comparison; Rename/RAB remain four-wide.
  val commitWidth             = args.lift(1).map(_.toInt).getOrElse(BundleParams().commitWidth)
  val enableRegCache          = args.lift(2).map(_.toBoolean).getOrElse(false)
  val enableReadRetryPriority = args.lift(3).map(_.toBoolean).getOrElse(true)
  require(Set(4, 8).contains(commitWidth), "backend retirement configuration must be 4 or 8")
  ChiselStage.emitSystemVerilogFile(
    new AnsBackend(
      BundleParams(
        commitWidth             = commitWidth,
        enableRegCache          = enableRegCache,
        enableReadRetryPriority = enableReadRetryPriority,
      )
    ),
    Array("--target-dir", targetDir),
  )
}
