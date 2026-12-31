// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

/** Standalone, parameter-identical RTL for the CSR structural comparison. */
object CSRElaborate extends App {
  require(args.length == 1, "usage: CSRElaborate <output-directory>")
  circt.stage.ChiselStage.emitSystemVerilogFile(
    new CSR(),
    Array("--target-dir", args(0)),
    Array("--disable-all-randomization", "--strip-debug-info"),
  )
}
