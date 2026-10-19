// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu

import java.nio.file.{Files, Path}
import ansercore.backend.Bundles.{FuOpType, FuType}
import ansercore.backend.decode.{Decode, DecodeTables, Riscv}

/** Export hardware encodings once. Immediate forms and hints may share a key with their register form. */
object ExuDpiCatalog {
  import Riscv._

  private val representatives = Seq(
    LUI         -> "LUI",
    AUIPC       -> "AUIPC",
    JAL         -> "JAL",
    JALR        -> "JALR",
    BEQ         -> "BEQ",
    BNE         -> "BNE",
    BLT         -> "BLT",
    BGE         -> "BGE",
    BLTU        -> "BLTU",
    BGEU        -> "BGEU",
    ADD         -> "ADD",
    SUB         -> "SUB",
    SLL         -> "SLL",
    SLT         -> "SLT",
    SLTU        -> "SLTU",
    XOR         -> "XOR",
    SRL         -> "SRL",
    SRA         -> "SRA",
    OR          -> "OR",
    AND         -> "AND",
    ADDW        -> "ADDW",
    SUBW        -> "SUBW",
    SLLW        -> "SLLW",
    SRLW        -> "SRLW",
    SRAW        -> "SRAW",
    MUL         -> "MUL",
    MULH        -> "MULH",
    MULHSU      -> "MULHSU",
    MULHU       -> "MULHU",
    MULW        -> "MULW",
    DIV         -> "DIV",
    DIVU        -> "DIVU",
    REM         -> "REM",
    REMU        -> "REMU",
    DIVW        -> "DIVW",
    DIVUW       -> "DIVUW",
    REMW        -> "REMW",
    REMUW       -> "REMUW",
    NTL_P1      -> "NTL_P1",
    MOP_R       -> "MOP_R",
    MOP_RR      -> "MOP_RR",
    ADD_UW      -> "ADD_UW",
    SH1ADD      -> "SH1ADD",
    SH1ADD_UW   -> "SH1ADD_UW",
    SH2ADD      -> "SH2ADD",
    SH2ADD_UW   -> "SH2ADD_UW",
    SH3ADD      -> "SH3ADD",
    SH3ADD_UW   -> "SH3ADD_UW",
    SLLI_UW     -> "SLLI_UW",
    ANDN        -> "ANDN",
    ORN         -> "ORN",
    XNOR        -> "XNOR",
    CLZ         -> "CLZ",
    CLZW        -> "CLZW",
    CTZ         -> "CTZ",
    CTZW        -> "CTZW",
    CPOP        -> "CPOP",
    CPOPW       -> "CPOPW",
    MIN         -> "MIN",
    MINU        -> "MINU",
    MAX         -> "MAX",
    MAXU        -> "MAXU",
    SEXT_B      -> "SEXT_B",
    SEXT_H      -> "SEXT_H",
    ZEXT_H      -> "ZEXT_H",
    ROL         -> "ROL",
    ROLW        -> "ROLW",
    ROR         -> "ROR",
    RORW        -> "RORW",
    ORC_B       -> "ORC_B",
    REV8        -> "REV8",
    BCLR        -> "BCLR",
    BEXT        -> "BEXT",
    BINV        -> "BINV",
    BSET        -> "BSET",
    CZERO_EQZ   -> "CZERO_EQZ",
    CZERO_NEZ   -> "CZERO_NEZ",
    FMADD_S     -> "FMADD_S",
    FMSUB_S     -> "FMSUB_S",
    FNMSUB_S    -> "FNMSUB_S",
    FNMADD_S    -> "FNMADD_S",
    FADD_S      -> "FADD_S",
    FSUB_S      -> "FSUB_S",
    FMUL_S      -> "FMUL_S",
    FDIV_S      -> "FDIV_S",
    FSQRT_S     -> "FSQRT_S",
    FSGNJ_S     -> "FSGNJ_S",
    FSGNJN_S    -> "FSGNJN_S",
    FSGNJX_S    -> "FSGNJX_S",
    FMIN_S      -> "FMIN_S",
    FMAX_S      -> "FMAX_S",
    FEQ_S       -> "FEQ_S",
    FLT_S       -> "FLT_S",
    FLE_S       -> "FLE_S",
    FCLASS_S    -> "FCLASS_S",
    FMV_X_W     -> "FMV_X_W",
    FMV_W_X     -> "FMV_W_X",
    FCVT_W_S    -> "FCVT_W_S",
    FCVT_WU_S   -> "FCVT_WU_S",
    FCVT_L_S    -> "FCVT_L_S",
    FCVT_LU_S   -> "FCVT_LU_S",
    FCVT_S_W    -> "FCVT_S_W",
    FCVT_S_WU   -> "FCVT_S_WU",
    FCVT_S_L    -> "FCVT_S_L",
    FCVT_S_LU   -> "FCVT_S_LU",
    FMADD_D     -> "FMADD_D",
    FMSUB_D     -> "FMSUB_D",
    FNMSUB_D    -> "FNMSUB_D",
    FNMADD_D    -> "FNMADD_D",
    FADD_D      -> "FADD_D",
    FSUB_D      -> "FSUB_D",
    FMUL_D      -> "FMUL_D",
    FDIV_D      -> "FDIV_D",
    FSQRT_D     -> "FSQRT_D",
    FSGNJ_D     -> "FSGNJ_D",
    FSGNJN_D    -> "FSGNJN_D",
    FSGNJX_D    -> "FSGNJX_D",
    FMIN_D      -> "FMIN_D",
    FMAX_D      -> "FMAX_D",
    FEQ_D       -> "FEQ_D",
    FLT_D       -> "FLT_D",
    FLE_D       -> "FLE_D",
    FCLASS_D    -> "FCLASS_D",
    FMV_X_D     -> "FMV_X_D",
    FMV_D_X     -> "FMV_D_X",
    FCVT_W_D    -> "FCVT_W_D",
    FCVT_WU_D   -> "FCVT_WU_D",
    FCVT_L_D    -> "FCVT_L_D",
    FCVT_LU_D   -> "FCVT_LU_D",
    FCVT_D_W    -> "FCVT_D_W",
    FCVT_D_WU   -> "FCVT_D_WU",
    FCVT_D_L    -> "FCVT_D_L",
    FCVT_D_LU   -> "FCVT_D_LU",
    FCVT_S_D    -> "FCVT_S_D",
    FCVT_D_S    -> "FCVT_D_S",
    FLI_S       -> "FLI_S",
    FLI_D       -> "FLI_D",
    FMINM_S     -> "FMINM_S",
    FMAXM_S     -> "FMAXM_S",
    FMINM_D     -> "FMINM_D",
    FMAXM_D     -> "FMAXM_D",
    FLEQ_S      -> "FLEQ_S",
    FLTQ_S      -> "FLTQ_S",
    FLEQ_D      -> "FLEQ_D",
    FLTQ_D      -> "FLTQ_D",
    FROUND_S    -> "FROUND_S",
    FROUND_D    -> "FROUND_D",
    FROUNDNX_S  -> "FROUNDNX_S",
    FROUNDNX_D  -> "FROUNDNX_D",
    FCVTMOD_W_D -> "FCVTMOD_W_D",
  )

  private val external = Set(FuType.csr, FuType.fence, FuType.ldu, FuType.stu, FuType.mou)
  private val rows     = DecodeTables.flat.collect {
    case (pattern, row: Decode) if !external(row.fuType) => pattern -> row
  }.toMap

  private def key(row: Decode): BigInt = {
    require(row.fuOpType.mask == (BigInt(1) << row.fuOpType.getWidth) - 1, s"ambiguous DPI opcode: $row")
    (BigInt(row.fuType) << 32) | row.fuOpType.value
  }

  def write(directory: Path): Unit = {
    require(FuType.width <= 32 && FuOpType.width <= 32)
    val entries   = representatives.map { case (pattern, name) => name -> rows(pattern) }
    val keys      = entries.map { case (_, row) => key(row) }
    require(keys.distinct.size == keys.size, "duplicate DPI opcode")
    val missing   = rows.values.filterNot(row => keys.contains(key(row)))
    require(missing.isEmpty, s"missing DPI operations: ${missing.mkString(", ")}")
    rows.values.groupBy(key).foreach { case (k, aliases) =>
      require(aliases.map(_.needsRoundingMode).toSet.size == 1, s"inconsistent rounding requirements for $k")
    }
    val constants = entries.map { case (name, row) => s"  $name = 0x${key(row).toString(16)}ULL," }
    val rounded   = entries.collect { case (name, row) if row.needsRoundingMode => s"  case Op::$name:" }
    val header    =
      s"""// Generated by ExuDpiCatalog from the scalar decode tables.
         |#pragma once
         |#include <cstdint>
         |
         |namespace exu_dpi {
         |enum class Op : std::uint64_t {
         |${constants.mkString("\n")}
         |};
         |constexpr bool needs_rm(Op op) {
         |  switch (op) {
         |${rounded.mkString("\n")}
         |    return true;
         |  default:
         |    return false;
         |  }
         |}
         |} // namespace exu_dpi
         |""".stripMargin
    Files.createDirectories(directory)
    Files.writeString(directory.resolve("exu_opcodes.hpp"), header)
    println(s"EXU DPI: exported ${keys.size} FU/op pairs covering ${rows.size} decode patterns to $directory")
  }

  def main(args: Array[String]): Unit = {
    require(args.length == 1, "expected output directory")
    write(Path.of(args.head))
  }
}
