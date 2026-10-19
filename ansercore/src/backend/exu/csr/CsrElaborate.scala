// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

/** Standalone, parameter-identical RTL for the CSR structural comparison. */
object CsrElaborate extends App {
  require(args.length == 1, "usage: CsrElaborate <output-directory>")
  circt.stage.ChiselStage.emitSystemVerilogFile(
    new Csr(),
    Array("--target-dir", args(0)),
    Array("--disable-all-randomization", "--strip-debug-info"),
  )
}
