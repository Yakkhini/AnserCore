package ansercore.backend.exu.csr

/** Standalone, parameter-identical RTL for the CSR structural comparison. */
object AnsCsrElaborate extends App {
  require(args.length == 1, "usage: AnsCsrElaborate <output-directory>")
  circt.stage.ChiselStage.emitSystemVerilogFile(
    new AnsCsr(),
    Array("--target-dir", args(0)),
    Array("--disable-all-randomization", "--strip-debug-info"),
  )
}
