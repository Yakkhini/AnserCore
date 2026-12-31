// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Self-contained scalar RVB23 decoder. Follows XiangShan's column-based decode tables while excluding vector,
 * multi-uop decode splitting, virtualization and debug decoding. Uses Chisel and local backend bundles without
 * Rocket dependencies. Each Decode contributes a List[BitPat] row to decodeTable; integer/FP conversions map to
 * existing scalar FuTypes. This is the backend.decode scalar decoding baseline.
 */
package ansercore.backend.decode

import ansercore.frontend.ifu.ibuffer.InstPacket

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.Bundles.{BundleParams, CommitType, DecodedInst, FUOpType, FUType, ImmType, SrcType}
import ansercore.backend.exu.csr.CSRDecodeState

/* Bit-pattern helpers replacing Rocket's implicit conversions. Patterns contain no wildcards (all-one mask), so
 * value yields the constant and mask.bitLength gives the width.
 */
object Bits {
  def constPat(value: Int, width: Int): BitPat = {
    require(width > 0, "decode column width must be positive")
    val bin    = value.toBinaryString
    val padded = "0" * math.max(0, width - bin.length) + bin
    require(padded.length == width, s"value $value does not fit in $width bits")
    BitPat("b" + padded)
  }

  def boolPat(value: Boolean): BitPat = if (value) BitPat("b1") else BitPat("b0")
}

/** Internal exception bitmap positions used after decoding the shared frontend packet. */
object DecodeExceptionBits {
  val IllegalInstruction = ExceptionBits.IllegalInstruction
  val FetchMisaligned    = ExceptionBits.FetchMisaligned
  val FetchAccessFault   = ExceptionBits.FetchAccessFault
  val FetchPageFault     = ExceptionBits.FetchPageFault
}

/* Zfa double-precision operations and Zicbop prefetch use Bundles FALUOpType/LSUOpType. */

/* Shared decode-column constants and default row. */
trait DecodeConstants {
  // Wildcards/constants here describe instruction patterns; use Bits.constPat/boolPat for fixed column values.
  def X = BitPat("b?")
  def N = BitPat("b0")
  def Y = BitPat("b1")
  def T = true
  def F = false

  /* Default row for unmatched instructions. Set isIllegal directly instead of XiangShan's INVALID_INSTR selImm
   * convention. DecodeColumns derives all column values.
   */
  def decodeDefault: List[BitPat] = DecodeColumns.defaults.toList
}

/* One scalar decode entry; generate() must produce columns in exactly the same order as decodeDefault. */
abstract class DecodeBase {
  def generate(): List[BitPat]
}

/* Scalar decode row: three source kinds, FU/opcode, control bits and immediate kind. DecodeColumns derives
 * values so generate/default/widths stay synchronized when columns change.
 */
final case class Decode(
  sources:           Seq[Int] = Seq(SrcType.None, SrcType.None, SrcType.None),
  fuType:            Int      = FUType.Other,
  fuOpType:          BitPat   = FUOpType.X,
  immType:           Int      = ImmType.None,
  intWen:            Boolean  = false,
  fpWen:             Boolean  = false,
  isIllegal:         Boolean  = false,
  waitForward:       Boolean  = false,
  blockBackward:     Boolean  = false,
  commitSelfFlush:   Boolean  = false,
  canROBCompress:    Boolean  = false,
  needsRoundingMode: Boolean  = false,
) extends DecodeBase {
  require(sources.length == 3, "scalar decode entries must describe three source slots")

  def generate(): List[BitPat] = DecodeColumns.all.map(_.encode(this)).toList
}

object Decode {

  /** Convenience for tables that naturally carry the opcode as a UInt literal. */
  def fromUInt(
    sources:                     Seq[Int],
    fuType:                      Int,
    fuOpType:                    UInt,
    immType:                     Int,
    intWen:                      Boolean,
    fpWen:                       Boolean,
    isIllegal:                   Boolean,
    waitForward:                 Boolean,
    blockBackward:               Boolean,
    commitSelfFlush:             Boolean,
    canROBCompress:              Boolean,
    needsRoundingMode:           Boolean,
  ): Decode = Decode(
    sources           = sources,
    fuType            = fuType,
    fuOpType          = BitPat(fuOpType),
    immType           = immType,
    intWen            = intWen,
    fpWen             = fpWen,
    isIllegal         = isIllegal,
    waitForward       = waitForward,
    blockBackward     = blockBackward,
    commitSelfFlush   = commitSelfFlush,
    canROBCompress    = canROBCompress,
    needsRoundingMode = needsRoundingMode,
  )
}

/* One decode column; encode converts row data into a BitPat at elaboration. */
sealed trait Column {
  def name:                String
  def width:               Int
  def default:             BitPat
  def encode(row: Decode): BitPat
}

object Column {
  final case class Bool(
    name:         String,
    defaultValue: Boolean,
    get:          Decode => Boolean,
  ) extends Column {
    val width                       = 1
    def default: BitPat             = Bits.boolPat(defaultValue)
    def encode(row: Decode): BitPat = Bits.boolPat(get(row))
  }

  final case class Enum(
    name:         String,
    width:        Int,
    defaultValue: Int,
    get:          Decode => Int,
  ) extends Column {
    def default: BitPat             = Bits.constPat(defaultValue, width)
    def encode(row: Decode): BitPat = Bits.constPat(get(row), width)
  }

  final case class Raw(
    name:    String,
    width:   Int,
    default: BitPat,
    get:     Decode => BitPat,
  ) extends Column {
    def encode(row: Decode): BitPat = get(row)
  }
}

/* Single decode-column contract for generate, default, columnWidths and field extraction. */
object DecodeColumns {
  import Column._

  val all: Seq[Column] = Seq(
    Enum("src0", SrcType.Width, SrcType.None, _.sources(0)),
    Enum("src1", SrcType.Width, SrcType.None, _.sources(1)),
    Enum("src2", SrcType.Width, SrcType.None, _.sources(2)),
    Enum("fuType", FUType.Width, FUType.Other, _.fuType),
    Raw("fuOpType", FUOpType.Width, FUOpType.X, _.fuOpType),
    Bool("intWen", false, _.intWen),
    Bool("fpWen", false, _.fpWen),
    Bool("isIllegal", true, _.isIllegal),
    Bool("blockBackward", false, _.blockBackward),
    Bool("commitSelfFlush", false, _.commitSelfFlush),
    Bool("canROBCompress", false, _.canROBCompress),
    Bool("waitForward", false, _.waitForward),
    Bool("needsRoundingMode", false, _.needsRoundingMode),
    Enum("immType", ImmType.Width, ImmType.None, _.immType),
  )

  val index: Map[String, Int] = all.map(_.name).zipWithIndex.toMap
  val widths: Seq[Int]        = all.map(_.width)
  val defaults: Seq[BitPat]   = all.map(_.default)

  require(index.size == all.size, "duplicate decode column name")
  require(widths.forall(_ > 0), "decode column width must be positive")
}

/* Common source-kind combinations shared by extension decode tables. */
trait DecodeSources {
  val noSources        = Seq(SrcType.None, SrcType.None, SrcType.None)
  val integerUnary     = Seq(SrcType.Integer, SrcType.None, SrcType.None)
  val integerBinary    = Seq(SrcType.Integer, SrcType.Integer, SrcType.None)
  val integerImmediate = Seq(SrcType.Integer, SrcType.Immediate, SrcType.None)
  val floatingUnary    = Seq(SrcType.Floating, SrcType.None, SrcType.None)
  val floatingBinary   = Seq(SrcType.Floating, SrcType.Floating, SrcType.None)
  val floatingTernary  = Seq(SrcType.Floating, SrcType.Floating, SrcType.Floating)

  /* Convenience constructor for one instruction-pattern-to-decoded-row entry. */
  def entry(
    pattern:           BitPat,
    sources:           Seq[Int],
    fu:                Int,
    op:                UInt,
    imm:               Int     = ImmType.None,
    intWen:            Boolean = false,
    fpWen:             Boolean = false,
    waitForward:       Boolean = false,
    blockBackward:     Boolean = false,
    commitSelfFlush:   Boolean = false,
    canROBCompress:    Boolean = false,
    needsRoundingMode: Boolean = false,
  ): (BitPat, DecodeBase) = pattern -> Decode.fromUInt(
    sources,
    fu,
    op,
    imm,
    intWen,
    fpWen,
    false,
    waitForward,
    blockBackward,
    commitSelfFlush,
    canROBCompress,
    needsRoundingMode,
  )
}

/* 32-bit scalar RVB23 instruction patterns; RVCExpander expands compressed instructions before lookup. */
object RISCV {
  def wildcards(count: Int): String                                                 = "?" * count
  def pattern(bits:    String): BitPat                                              = BitPat("b" + bits)
  def masked(value: BigInt, mask: BigInt): BitPat                                   = {
    val bits = (31 to 0 by -1).map { bit =>
      if (((mask >> bit) & 1) == 1) {
        if (((value >> bit) & 1) == 1) "1" else "0"
      } else "?"
    }.mkString
    pattern(bits)
  }
  def rType(funct7: String, funct3: String, opcode: String = "0110011"): BitPat     =
    pattern(s"$funct7${wildcards(10)}$funct3${wildcards(5)}$opcode")
  def iType(funct3: String, opcode: String = "0010011"): BitPat                     =
    pattern(s"${wildcards(12)}${wildcards(5)}$funct3${wildcards(5)}$opcode")
  def shiftType(funct6: String, funct3: String, opcode: String = "0010011"): BitPat =
    pattern(s"$funct6${wildcards(11)}$funct3${wildcards(5)}$opcode")
  def rTypeW(funct7:   String, funct3: String): BitPat                              = rType(funct7, funct3, "0111011")
  def iTypeW(funct3:   String): BitPat                                              = iType(funct3, "0011011")
  def branchType(funct3: String): BitPat                                            =
    pattern(s"${wildcards(7)}${wildcards(5)}${wildcards(5)}$funct3${wildcards(5)}1100011")
  def loadType(funct3: String, opcode: String = "0000011"): BitPat                  =
    pattern(s"${wildcards(12)}${wildcards(5)}$funct3${wildcards(5)}$opcode")
  def storeType(funct3: String, opcode: String = "0100011"): BitPat                 =
    pattern(s"${wildcards(7)}${wildcards(5)}${wildcards(5)}$funct3${wildcards(5)}$opcode")
  def fpType(funct7:   String, funct3: String): BitPat                              = rType(funct7, funct3, "1010011")
  def fpFMA(fmt:       String, opcode: String): BitPat                              = pattern(s"${wildcards(5)}$fmt${wildcards(18)}$opcode")
  def atomicType(funct5: String, funct3: String, rs2: String = "?????"): BitPat     =
    pattern(s"$funct5??$rs2${wildcards(5)}$funct3${wildcards(5)}0101111")

  // RV64I and scalar control flow.
  val LB    = loadType("000")
  val LH    = loadType("001")
  val LW    = loadType("010")
  val LD    = loadType("011")
  val LBU   = loadType("100")
  val LHU   = loadType("101")
  val LWU   = loadType("110")
  val SB    = storeType("000")
  val SH    = storeType("001")
  val SW    = storeType("010")
  val SD    = storeType("011")
  val LUI   = pattern(s"${wildcards(20)}${wildcards(5)}0110111")
  val AUIPC = pattern(s"${wildcards(20)}${wildcards(5)}0010111")
  val JAL   = pattern(s"${wildcards(20)}${wildcards(5)}1101111")
  val JALR  = iType("000", "1100111")
  val BEQ   = branchType("000")
  val BNE   = branchType("001")
  val BLT   = branchType("100")
  val BGE   = branchType("101")
  val BLTU  = branchType("110")
  val BGEU  = branchType("111")

  val ADDI  = iType("000")
  val SLTI  = iType("010")
  val SLTIU = iType("011")
  val XORI  = iType("100")
  val ORI   = iType("110")
  val ANDI  = iType("111")
  val SLLI  = shiftType("000000", "001")
  val SRLI  = shiftType("000000", "101")
  val SRAI  = shiftType("010000", "101")
  val ADD   = rType("0000000", "000")
  val SUB   = rType("0100000", "000")
  val SLL   = rType("0000000", "001")
  val SLT   = rType("0000000", "010")
  val SLTU  = rType("0000000", "011")
  val XOR   = rType("0000000", "100")
  val SRL   = rType("0000000", "101")
  val SRA   = rType("0100000", "101")
  val OR    = rType("0000000", "110")
  val AND   = rType("0000000", "111")

  val ADDIW = iTypeW("000")
  val SLLIW = pattern(s"0000000${wildcards(10)}001${wildcards(5)}0011011")
  val SRLIW = pattern(s"0000000${wildcards(10)}101${wildcards(5)}0011011")
  val SRAIW = pattern(s"0100000${wildcards(10)}101${wildcards(5)}0011011")
  val ADDW  = rTypeW("0000000", "000")
  val SUBW  = rTypeW("0100000", "000")
  val SLLW  = rTypeW("0000000", "001")
  val SRLW  = rTypeW("0000000", "101")
  val SRAW  = rTypeW("0100000", "101")

  // M extension.
  val MUL    = rType("0000001", "000")
  val MULH   = rType("0000001", "001")
  val MULHSU = rType("0000001", "010")
  val MULHU  = rType("0000001", "011")
  val DIV    = rType("0000001", "100")
  val DIVU   = rType("0000001", "101")
  val REM    = rType("0000001", "110")
  val REMU   = rType("0000001", "111")
  val MULW   = rTypeW("0000001", "000")
  val DIVW   = rTypeW("0000001", "100")
  val DIVUW  = rTypeW("0000001", "101")
  val REMW   = rTypeW("0000001", "110")
  val REMUW  = rTypeW("0000001", "111")

  // A extension, excluding compare-and-swap instructions that require an additional multiword execution contract.
  val LR_W      = atomicType("00010", "010", "00000")
  val SC_W      = atomicType("00011", "010")
  val AMOSWAP_W = atomicType("00001", "010")
  val AMOADD_W  = atomicType("00000", "010")
  val AMOXOR_W  = atomicType("00100", "010")
  val AMOAND_W  = atomicType("01100", "010")
  val AMOOR_W   = atomicType("01000", "010")
  val AMOMIN_W  = atomicType("10000", "010")
  val AMOMAX_W  = atomicType("10100", "010")
  val AMOMINU_W = atomicType("11000", "010")
  val AMOMAXU_W = atomicType("11100", "010")
  val LR_D      = atomicType("00010", "011", "00000")
  val SC_D      = atomicType("00011", "011")
  val AMOSWAP_D = atomicType("00001", "011")
  val AMOADD_D  = atomicType("00000", "011")
  val AMOXOR_D  = atomicType("00100", "011")
  val AMOAND_D  = atomicType("01100", "011")
  val AMOOR_D   = atomicType("01000", "011")
  val AMOMIN_D  = atomicType("10000", "011")
  val AMOMAX_D  = atomicType("10100", "011")
  val AMOMINU_D = atomicType("11000", "011")
  val AMOMAXU_D = atomicType("11100", "011")

  // Zba/Zbb/Zbs/Zicond: the RVB23 B subset plus Zicond.
  val ADD_UW    = rType("0000100", "000", "0111011")
  val SH1ADD    = rType("0010000", "010")
  val SH1ADD_UW = rType("0010000", "010", "0111011")
  val SH2ADD    = rType("0010000", "100")
  val SH2ADD_UW = rType("0010000", "100", "0111011")
  val SH3ADD    = rType("0010000", "110")
  val SH3ADD_UW = rType("0010000", "110", "0111011")
  val SLLI_UW   = shiftType("000010", "001", "0011011")
  val ANDN      = rType("0100000", "111")
  val ORN       = rType("0100000", "110")
  val XNOR      = rType("0100000", "100")
  val CLZ       = pattern("011000000000?????001?????0010011")
  val CLZW      = pattern("011000000000?????001?????0011011")
  val CTZ       = pattern("011000000001?????001?????0010011")
  val CTZW      = pattern("011000000001?????001?????0011011")
  val CPOP      = pattern("011000000010?????001?????0010011")
  val CPOPW     = pattern("011000000010?????001?????0011011")
  val MIN       = rType("0000101", "100")
  val MINU      = rType("0000101", "101")
  val MAX       = rType("0000101", "110")
  val MAXU      = rType("0000101", "111")
  val SEXT_B    = pattern("011000000100?????001?????0010011")
  val SEXT_H    = pattern("011000000101?????001?????0010011")
  val ZEXT_H    = pattern("000010000000?????100?????0111011")
  val ROL       = rType("0110000", "001")
  val ROLW      = rTypeW("0110000", "001")
  val ROR       = rType("0110000", "101")
  val RORW      = rTypeW("0110000", "101")
  val RORI      = shiftType("011000", "101")
  val RORIW     = pattern("0110000??????????101?????0011011")
  val ORC_B     = pattern("001010000111?????101?????0010011")
  val REV8      = pattern("011010111000?????101?????0010011")
  val BCLR      = rType("0100100", "001")
  val BCLRI     = shiftType("010010", "001")
  val BEXT      = rType("0100100", "101")
  val BEXTI     = shiftType("010010", "101")
  val BINV      = rType("0110100", "001")
  val BINVI     = shiftType("011010", "001")
  val BSET      = rType("0010100", "001")
  val BSETI     = shiftType("001010", "001")
  val CZERO_EQZ = rType("0000111", "101")
  val CZERO_NEZ = rType("0000111", "111")

  // F/D encodings. H encodings are kept as reference constants but are not
  // inserted into the RVB23 mandatory decode table below (Zfhmin is optional).
  val FLW       = loadType("010", "0000111")
  val FLD       = loadType("011", "0000111")
  val FLH       = loadType("001", "0000111")
  val FSW       = storeType("010", "0100111")
  val FSD       = storeType("011", "0100111")
  val FSH       = storeType("001", "0100111")
  val FADD_S    = pattern("0000000??????????????????1010011")
  val FSUB_S    = pattern("0000100??????????????????1010011")
  val FMUL_S    = pattern("0001000??????????????????1010011")
  val FDIV_S    = pattern("0001100??????????????????1010011")
  val FSQRT_S   = pattern("010110000000?????????????1010011")
  val FMIN_S    = fpType("0010100", "000")
  val FMAX_S    = fpType("0010100", "001")
  val FSGNJ_S   = fpType("0010000", "000")
  val FSGNJN_S  = fpType("0010000", "001")
  val FSGNJX_S  = fpType("0010000", "010")
  val FEQ_S     = fpType("1010000", "010")
  val FLE_S     = fpType("1010000", "000")
  val FLT_S     = fpType("1010000", "001")
  val FLEQ_S    = fpType("1010000", "100")
  val FLTQ_S    = fpType("1010000", "101")
  val FCLASS_S  = pattern("111000000000?????001?????1010011")
  val FADD_D    = pattern("0000001??????????????????1010011")
  val FSUB_D    = pattern("0000101??????????????????1010011")
  val FMUL_D    = pattern("0001001??????????????????1010011")
  val FDIV_D    = pattern("0001101??????????????????1010011")
  val FSQRT_D   = pattern("010110100000?????????????1010011")
  val FMIN_D    = fpType("0010101", "000")
  val FMAX_D    = fpType("0010101", "001")
  val FSGNJ_D   = fpType("0010001", "000")
  val FSGNJN_D  = fpType("0010001", "001")
  val FSGNJX_D  = fpType("0010001", "010")
  val FEQ_D     = fpType("1010001", "010")
  val FLE_D     = fpType("1010001", "000")
  val FLT_D     = fpType("1010001", "001")
  val FLEQ_D    = fpType("1010001", "100")
  val FLTQ_D    = fpType("1010001", "101")
  val FCLASS_D  = pattern("111000100000?????001?????1010011")
  val FMADD_S   = fpFMA("00", "1000011")
  val FMSUB_S   = fpFMA("00", "1000111")
  val FNMSUB_S  = fpFMA("00", "1001011")
  val FNMADD_S  = fpFMA("00", "1001111")
  val FMADD_D   = fpFMA("01", "1000011")
  val FMSUB_D   = fpFMA("01", "1000111")
  val FNMSUB_D  = fpFMA("01", "1001011")
  val FNMADD_D  = fpFMA("01", "1001111")
  val FMV_X_W   = pattern("111000000000?????000?????1010011")
  val FMV_W_X   = pattern("111100000000?????000?????1010011")
  val FMV_X_D   = pattern("111000100000?????000?????1010011")
  val FMV_D_X   = pattern("111100100000?????000?????1010011")
  val FMV_X_H   = pattern("111001000000?????000?????1010011")
  val FMV_H_X   = pattern("111101000000?????000?????1010011")
  val FCVT_W_S  = pattern("110000000000?????????????1010011")
  val FCVT_WU_S = pattern("110000000001?????????????1010011")
  val FCVT_L_S  = pattern("110000000010?????????????1010011")
  val FCVT_LU_S = pattern("110000000011?????????????1010011")
  val FCVT_S_W  = pattern("110100000000?????????????1010011")
  val FCVT_S_WU = pattern("110100000001?????????????1010011")
  val FCVT_S_L  = pattern("110100000010?????????????1010011")
  val FCVT_S_LU = pattern("110100000011?????????????1010011")
  val FCVT_W_D  = pattern("110000100000?????????????1010011")
  val FCVT_WU_D = pattern("110000100001?????????????1010011")
  val FCVT_L_D  = pattern("110000100010?????????????1010011")
  val FCVT_LU_D = pattern("110000100011?????????????1010011")
  val FCVT_D_W  = pattern("110100100000?????????????1010011")
  val FCVT_D_WU = pattern("110100100001?????????????1010011")
  val FCVT_D_L  = pattern("110100100010?????????????1010011")
  val FCVT_D_LU = pattern("110100100011?????????????1010011")
  val FCVT_S_D  = pattern("010000000001?????????????1010011")
  val FCVT_D_S  = pattern("010000100000?????????????1010011")
  val FCVT_S_H  = pattern("010000000010?????????????1010011")
  val FCVT_H_S  = pattern("010001000000?????????????1010011")

  // Zfa.
  val FLI_S       = pattern("111100000001?????000?????1010011")
  val FLI_D       = pattern("111100100001?????000?????1010011")
  val FLI_H       = pattern("111101000001?????000?????1010011")
  val FMINM_S     = fpType("0010100", "010")
  val FMAXM_S     = fpType("0010100", "011")
  val FMINM_D     = fpType("0010101", "010")
  val FMAXM_D     = fpType("0010101", "011")
  val FROUND_S    = pattern("010000000100?????????????1010011")
  val FROUND_D    = pattern("010000100100?????????????1010011")
  val FROUNDNX_S  = pattern("010000000101?????????????1010011")
  val FROUNDNX_D  = pattern("010000100101?????????????1010011")
  val FCVTMOD_W_D = pattern("110000101000?????001?????1010011")

  // Privilege, ordering and cache management.
  val CSRRW      = iType("001", "1110011")
  val CSRRS      = iType("010", "1110011")
  val CSRRC      = iType("011", "1110011")
  val CSRRWI     = iType("101", "1110011")
  val CSRRSI     = iType("110", "1110011")
  val CSRRCI     = iType("111", "1110011")
  val ECALL      = pattern("00000000000000000000000001110011")
  val EBREAK     = pattern("00000000000100000000000001110011")
  val SRET       = pattern("00010000001000000000000001110011")
  val MRET       = pattern("00110000001000000000000001110011")
  val WFI        = pattern("00010000010100000000000001110011")
  val SFENCE_VMA = pattern("0001001??????????000000001110011")
  val FENCE      = iType("000", "0001111")
  val FENCE_I    = iType("001", "0001111")
  val PAUSE      = pattern("00000001000000000000000000001111")
  val WRS_NTO    = pattern("00000000110100000000000001110011")
  val WRS_STO    = pattern("00000001110100000000000001110011")
  val CBO_INVAL  = pattern("000000000000?????010000000001111")
  val CBO_CLEAN  = pattern("000000000001?????010000000001111")
  val CBO_FLUSH  = pattern("000000000010?????010000000001111")
  val CBO_ZERO   = pattern("000000000100?????010000000001111")
  // Zicbop. The low five immediate bits are fixed to zero.
  val PREFETCH_I = masked(BigInt("6013", 16), BigInt("1f07fff", 16))
  val PREFETCH_R = masked(BigInt("106013", 16), BigInt("1f07fff", 16))
  val PREFETCH_W = masked(BigInt("306013", 16), BigInt("1f07fff", 16))
  // Zihintntl aliases. They are hints, so they must not create an rs2 dependency.
  val NTL_P1     = pattern("00000000001000000000000000110011")
  val NTL_PALL   = pattern("00000000001100000000000000110011")
  val NTL_S1     = pattern("00000000010000000000000000110011")
  val NTL_ALL    = pattern("00000000010100000000000000110011")
  val MOP_R      = pattern("1?00??0111???????100?????1110011")
  val MOP_RR     = pattern("1?00??1??????????100?????1110011")
}

/* Integer, multiply/divide, control-flow, atomic and memory operations. */
object IntDecode extends DecodeConstants with DecodeSources {
  import RISCV._

  val decodeArray: Array[(BitPat, DecodeBase)] = Array(
    // RV64I memory operations.
    entry(LB, integerImmediate, FUType.LDU, LSUOpType.lb, ImmType.I, intWen                                     = true),
    entry(LH, integerImmediate, FUType.LDU, LSUOpType.lh, ImmType.I, intWen                                     = true),
    entry(LW, integerImmediate, FUType.LDU, LSUOpType.lw, ImmType.I, intWen                                     = true),
    entry(LD, integerImmediate, FUType.LDU, LSUOpType.ld, ImmType.I, intWen                                     = true),
    entry(LBU, integerImmediate, FUType.LDU, LSUOpType.lbu, ImmType.I, intWen                                   = true),
    entry(LHU, integerImmediate, FUType.LDU, LSUOpType.lhu, ImmType.I, intWen                                   = true),
    entry(LWU, integerImmediate, FUType.LDU, LSUOpType.lwu, ImmType.I, intWen                                   = true),
    entry(SB, integerBinary, FUType.STU, LSUOpType.sb, ImmType.S),
    entry(SH, integerBinary, FUType.STU, LSUOpType.sh, ImmType.S),
    entry(SW, integerBinary, FUType.STU, LSUOpType.sw, ImmType.S),
    entry(SD, integerBinary, FUType.STU, LSUOpType.sd, ImmType.S),
    entry(LUI, Seq(SrcType.None, SrcType.Immediate, SrcType.None), FUType.ALU, ALUOpType.lui, ImmType.U, intWen = true),
    entry(
      AUIPC,
      Seq(SrcType.None, SrcType.Immediate, SrcType.None),
      FUType.ALU,
      ALUOpType.auipc,
      ImmType.U,
      intWen                                                                                                    = true,
    ),
    // RV64I arithmetic operations.
    entry(ADDI, integerImmediate, FUType.ALU, ALUOpType.add, ImmType.I, intWen                                  = true, canROBCompress = true),
    entry(SLTI, integerImmediate, FUType.ALU, ALUOpType.slt, ImmType.I, intWen                                  = true, canROBCompress = true),
    entry(SLTIU, integerImmediate, FUType.ALU, ALUOpType.sltu, ImmType.I, intWen                                = true, canROBCompress = true),
    entry(XORI, integerImmediate, FUType.ALU, ALUOpType.xor, ImmType.I, intWen                                  = true, canROBCompress = true),
    entry(ORI, integerImmediate, FUType.ALU, ALUOpType.or, ImmType.I, intWen                                    = true, canROBCompress = true),
    entry(ANDI, integerImmediate, FUType.ALU, ALUOpType.and, ImmType.I, intWen                                  = true, canROBCompress = true),
    entry(SLLI, integerImmediate, FUType.ALU, ALUOpType.slli, ImmType.I, intWen                                 = true, canROBCompress = true),
    entry(SRLI, integerImmediate, FUType.ALU, ALUOpType.srli, ImmType.I, intWen                                 = true, canROBCompress = true),
    entry(SRAI, integerImmediate, FUType.ALU, ALUOpType.srai, ImmType.I, intWen                                 = true, canROBCompress = true),
    entry(ADD, integerBinary, FUType.ALU, ALUOpType.add, intWen                                                 = true, canROBCompress = true),
    entry(SUB, integerBinary, FUType.ALU, ALUOpType.sub, intWen                                                 = true, canROBCompress = true),
    entry(SLL, integerBinary, FUType.ALU, ALUOpType.sll, intWen                                                 = true, canROBCompress = true),
    entry(SLT, integerBinary, FUType.ALU, ALUOpType.slt, intWen                                                 = true, canROBCompress = true),
    entry(SLTU, integerBinary, FUType.ALU, ALUOpType.sltu, intWen                                               = true, canROBCompress = true),
    entry(XOR, integerBinary, FUType.ALU, ALUOpType.xor, intWen                                                 = true, canROBCompress = true),
    entry(SRL, integerBinary, FUType.ALU, ALUOpType.srl, intWen                                                 = true, canROBCompress = true),
    entry(SRA, integerBinary, FUType.ALU, ALUOpType.sra, intWen                                                 = true, canROBCompress = true),
    entry(OR, integerBinary, FUType.ALU, ALUOpType.or, intWen                                                   = true, canROBCompress = true),
    entry(AND, integerBinary, FUType.ALU, ALUOpType.and, intWen                                                 = true, canROBCompress = true),
    entry(ADDIW, integerImmediate, FUType.ALU, ALUOpType.addw, ImmType.I, intWen                                = true, canROBCompress = true),
    entry(SLLIW, integerImmediate, FUType.ALU, ALUOpType.slliw, ImmType.I, intWen                               = true, canROBCompress = true),
    entry(SRLIW, integerImmediate, FUType.ALU, ALUOpType.srliw, ImmType.I, intWen                               = true, canROBCompress = true),
    entry(SRAIW, integerImmediate, FUType.ALU, ALUOpType.sraiw, ImmType.I, intWen                               = true, canROBCompress = true),
    entry(ADDW, integerBinary, FUType.ALU, ALUOpType.addw, intWen                                               = true, canROBCompress = true),
    entry(SUBW, integerBinary, FUType.ALU, ALUOpType.subw, intWen                                               = true, canROBCompress = true),
    entry(SLLW, integerBinary, FUType.ALU, ALUOpType.sllw, intWen                                               = true, canROBCompress = true),
    entry(SRLW, integerBinary, FUType.ALU, ALUOpType.srlw, intWen                                               = true, canROBCompress = true),
    entry(SRAW, integerBinary, FUType.ALU, ALUOpType.sraw, intWen                                               = true, canROBCompress = true),
    // M extension.
    entry(MUL, integerBinary, FUType.MUL, MULOpType.mul, intWen                                                 = true, canROBCompress = true),
    entry(MULH, integerBinary, FUType.MUL, MULOpType.mulh, intWen                                               = true, canROBCompress = true),
    entry(MULHSU, integerBinary, FUType.MUL, MULOpType.mulhsu, intWen                                           = true, canROBCompress = true),
    entry(MULHU, integerBinary, FUType.MUL, MULOpType.mulhu, intWen                                             = true, canROBCompress = true),
    entry(MULW, integerBinary, FUType.MUL, MULOpType.mulw, intWen                                               = true, canROBCompress = true),
    entry(DIV, integerBinary, FUType.DIV, DIVOpType.div, intWen                                                 = true, canROBCompress = true),
    entry(DIVU, integerBinary, FUType.DIV, DIVOpType.divu, intWen                                               = true, canROBCompress = true),
    entry(REM, integerBinary, FUType.DIV, DIVOpType.rem, intWen                                                 = true, canROBCompress = true),
    entry(REMU, integerBinary, FUType.DIV, DIVOpType.remu, intWen                                               = true, canROBCompress = true),
    entry(DIVW, integerBinary, FUType.DIV, DIVOpType.divw, intWen                                               = true, canROBCompress = true),
    entry(DIVUW, integerBinary, FUType.DIV, DIVOpType.divuw, intWen                                             = true, canROBCompress = true),
    entry(REMW, integerBinary, FUType.DIV, DIVOpType.remw, intWen                                               = true, canROBCompress = true),
    entry(REMUW, integerBinary, FUType.DIV, DIVOpType.remuw, intWen                                             = true, canROBCompress = true),
    // Jumps and conditional branches.
    entry(
      JAL,
      Seq(SrcType.None, SrcType.Immediate, SrcType.None),
      FUType.JMP,
      JumpOpType.jal,
      ImmType.J,
      intWen                                                                                                    = true,
    ),
    entry(JALR, integerImmediate, FUType.JMP, JumpOpType.jalr, ImmType.I, intWen                                = true),
    entry(BEQ, integerBinary, FUType.BRH, BRUOpType.beq, ImmType.B),
    entry(BNE, integerBinary, FUType.BRH, BRUOpType.bne, ImmType.B),
    entry(BLT, integerBinary, FUType.BRH, BRUOpType.blt, ImmType.B),
    entry(BGE, integerBinary, FUType.BRH, BRUOpType.bge, ImmType.B),
    entry(BLTU, integerBinary, FUType.BRH, BRUOpType.bltu, ImmType.B),
    entry(BGEU, integerBinary, FUType.BRH, BRUOpType.bgeu, ImmType.B),
    // A extension.
    entry(LR_W, integerUnary, FUType.MOU, LSUOpType.lrW, intWen                                                 = true, waitForward    = true, blockBackward = true),
    entry(SC_W, integerBinary, FUType.MOU, LSUOpType.scW, intWen                                                = true, waitForward    = true, blockBackward = true),
    entry(
      AMOSWAP_W,
      integerBinary,
      FUType.MOU,
      LSUOpType.amoswapW,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(
      AMOADD_W,
      integerBinary,
      FUType.MOU,
      LSUOpType.amoaddW,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(
      AMOXOR_W,
      integerBinary,
      FUType.MOU,
      LSUOpType.amoxorW,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(
      AMOAND_W,
      integerBinary,
      FUType.MOU,
      LSUOpType.amoandW,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(
      AMOOR_W,
      integerBinary,
      FUType.MOU,
      LSUOpType.amoorW,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(
      AMOMIN_W,
      integerBinary,
      FUType.MOU,
      LSUOpType.amominW,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(
      AMOMINU_W,
      integerBinary,
      FUType.MOU,
      LSUOpType.amominuW,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(
      AMOMAX_W,
      integerBinary,
      FUType.MOU,
      LSUOpType.amomaxW,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(
      AMOMAXU_W,
      integerBinary,
      FUType.MOU,
      LSUOpType.amomaxuW,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(LR_D, integerUnary, FUType.MOU, LSUOpType.lrD, intWen                                                 = true, waitForward    = true, blockBackward = true),
    entry(SC_D, integerBinary, FUType.MOU, LSUOpType.scD, intWen                                                = true, waitForward    = true, blockBackward = true),
    entry(
      AMOSWAP_D,
      integerBinary,
      FUType.MOU,
      LSUOpType.amoswapD,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(
      AMOADD_D,
      integerBinary,
      FUType.MOU,
      LSUOpType.amoaddD,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(
      AMOXOR_D,
      integerBinary,
      FUType.MOU,
      LSUOpType.amoxorD,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(
      AMOAND_D,
      integerBinary,
      FUType.MOU,
      LSUOpType.amoandD,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(
      AMOOR_D,
      integerBinary,
      FUType.MOU,
      LSUOpType.amoorD,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(
      AMOMIN_D,
      integerBinary,
      FUType.MOU,
      LSUOpType.amominD,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(
      AMOMINU_D,
      integerBinary,
      FUType.MOU,
      LSUOpType.amominuD,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(
      AMOMAX_D,
      integerBinary,
      FUType.MOU,
      LSUOpType.amomaxD,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
    entry(
      AMOMAXU_D,
      integerBinary,
      FUType.MOU,
      LSUOpType.amomaxuD,
      intWen                                                                                                    = true,
      waitForward                                                                                               = true,
      blockBackward                                                                                             = true,
    ),
  )
}

/* Mandatory RVB23 B subsets (Zba/Zbb/Zbs) and Zicond. */
object BitmanipDecode extends DecodeConstants with DecodeSources {
  import RISCV._

  def bin(pattern: BitPat, op: UInt): (BitPat, DecodeBase) =
    entry(pattern, integerBinary, FUType.BKU, op, intWen = true, canROBCompress = true)
  def un(pattern: BitPat, op: UInt): (BitPat, DecodeBase)  =
    entry(pattern, integerUnary, FUType.BKU, op, intWen = true, canROBCompress = true)
  def imm(pattern: BitPat, op: UInt): (BitPat, DecodeBase) =
    entry(pattern, integerImmediate, FUType.BKU, op, ImmType.I, intWen = true, canROBCompress = true)

  val decodeArray: Array[(BitPat, DecodeBase)] = Array(
    bin(ADD_UW, BKUOpType.addUw),
    bin(SH1ADD, BKUOpType.sh1add),
    bin(SH1ADD_UW, BKUOpType.sh1addUw),
    bin(SH2ADD, BKUOpType.sh2add),
    bin(SH2ADD_UW, BKUOpType.sh2addUw),
    bin(SH3ADD, BKUOpType.sh3add),
    bin(SH3ADD_UW, BKUOpType.sh3addUw),
    imm(SLLI_UW, BKUOpType.slliUw),
    bin(ANDN, BKUOpType.andn),
    bin(ORN, BKUOpType.orn),
    bin(XNOR, BKUOpType.xnor),
    un(CLZ, BKUOpType.clz),
    un(CLZW, BKUOpType.clzw),
    un(CTZ, BKUOpType.ctz),
    un(CTZW, BKUOpType.ctzw),
    un(CPOP, BKUOpType.cpop),
    un(CPOPW, BKUOpType.cpopw),
    bin(MIN, BKUOpType.min),
    bin(MINU, BKUOpType.minu),
    bin(MAX, BKUOpType.max),
    bin(MAXU, BKUOpType.maxu),
    un(SEXT_B, BKUOpType.sextb),
    un(SEXT_H, BKUOpType.sexth),
    un(ZEXT_H, BKUOpType.zexth),
    bin(ROL, BKUOpType.rol),
    bin(ROLW, BKUOpType.rolw),
    bin(ROR, BKUOpType.ror),
    bin(RORW, BKUOpType.rorw),
    imm(RORI, BKUOpType.rori),
    imm(RORIW, BKUOpType.roriw),
    un(ORC_B, BKUOpType.orcb),
    un(REV8, BKUOpType.rev8),
    bin(BCLR, BKUOpType.bclr),
    imm(BCLRI, BKUOpType.bclri),
    bin(BEXT, BKUOpType.bext),
    imm(BEXTI, BKUOpType.bexti),
    bin(BINV, BKUOpType.binv),
    imm(BINVI, BKUOpType.binvi),
    bin(BSET, BKUOpType.bset),
    imm(BSETI, BKUOpType.bseti),
    bin(CZERO_EQZ, BKUOpType.czeroEqz),
    bin(CZERO_NEZ, BKUOpType.czeroNez),
  )
}

/* Scalar F/D decode. Optional Zfhmin encodings remain reference constants in RISCV but are excluded from
 * decodeArray. Operations placed in XiangShan's vector pipelines, such as int/FP conversions and FP immediates,
 * map here to scalar fcvt, falu, fmac and fdiv.
 */
object FPDecode extends DecodeConstants with DecodeSources {
  import RISCV._

  val fpLoadSource  = integerImmediate
  val fpStoreSource = Seq(SrcType.Integer, SrcType.Floating, SrcType.None)

  def fpBin(
    pattern:            BitPat,
    op:                 UInt,
    fu:                 Int     = FUType.FALU,
    intWen:             Boolean = false,
    needsRM:            Boolean = false,
  ): (BitPat, DecodeBase)                                                                =
    entry(
      pattern,
      floatingBinary,
      fu,
      op,
      intWen            = intWen,
      fpWen             = !intWen,
      canROBCompress    = true,
      needsRoundingMode = needsRM,
    )
  def fpUn(
    pattern:            BitPat,
    op:                 UInt,
    fu:                 Int     = FUType.FALU,
    intWen:             Boolean = false,
    needsRM:            Boolean = false,
  ): (BitPat, DecodeBase)                                                                =
    entry(
      pattern,
      floatingUnary,
      fu,
      op,
      intWen            = intWen,
      fpWen             = !intWen,
      canROBCompress    = true,
      needsRoundingMode = needsRM,
    )
  def fpFMAEntry(pattern: BitPat, op: UInt, fu: Int = FUType.FMAC): (BitPat, DecodeBase) =
    entry(pattern, floatingTernary, fu, op, fpWen = true, canROBCompress = true, needsRoundingMode = true)
  def toInt(pattern: BitPat, op: UInt): (BitPat, DecodeBase)                             =
    entry(pattern, floatingUnary, FUType.FCVT, op, intWen = true, canROBCompress = true, needsRoundingMode = true)
  def toFP(pattern: BitPat, op: UInt): (BitPat, DecodeBase)                              =
    entry(pattern, integerUnary, FUType.FCVT, op, fpWen = true, canROBCompress = true, needsRoundingMode = true)
  // Bit moves between integer and FP registers use fcvt without arithmetic.
  def move(pattern: BitPat, op: UInt, fromInteger: Boolean): (BitPat, DecodeBase)        =
    entry(
      pattern,
      if (fromInteger) integerUnary else floatingUnary,
      FUType.FCVT,
      op,
      intWen         = !fromInteger,
      fpWen          = fromInteger,
      canROBCompress = true,
    )

  val decodeArray: Array[(BitPat, DecodeBase)] = Array(
    // RVB23U64 mandatory F/D loads and stores.
    entry(FLW, fpLoadSource, FUType.LDU, LSUOpType.flw, ImmType.I, fpWen = true),
    entry(FLD, fpLoadSource, FUType.LDU, LSUOpType.fld, ImmType.I, fpWen = true),
    entry(FSW, fpStoreSource, FUType.STU, LSUOpType.fsw, ImmType.S),
    entry(FSD, fpStoreSource, FUType.STU, LSUOpType.fsd, ImmType.S),
    // Single-precision arithmetic and comparisons.
    fpBin(FADD_S, FALUOpType.faddS, needsRM                              = true),
    fpBin(FSUB_S, FALUOpType.fsubS, needsRM                              = true),
    fpBin(FMUL_S, FMACOpType.fmulS, fu                                   = FUType.FMAC, needsRM = true),
    fpBin(FDIV_S, FDivSqrtOpType.fdivS, fu                               = FUType.FDIV, needsRM = true),
    fpUn(FSQRT_S, FDivSqrtOpType.fsqrtS, fu                              = FUType.FDIV, needsRM = true),
    fpBin(FMIN_S, FALUOpType.fminS),
    fpBin(FMAX_S, FALUOpType.fmaxS),
    fpBin(FSGNJ_S, FALUOpType.fsgnjS),
    fpBin(FSGNJN_S, FALUOpType.fsgnjnS),
    fpBin(FSGNJX_S, FALUOpType.fsgnjxS),
    fpBin(FEQ_S, FALUOpType.feqS, intWen                                 = true),
    fpBin(FLE_S, FALUOpType.fleS, intWen                                 = true),
    fpBin(FLT_S, FALUOpType.fltS, intWen                                 = true),
    fpUn(FCLASS_S, FALUOpType.fclassS, intWen                            = true),
    // Double-precision arithmetic and comparisons.
    fpBin(FADD_D, FALUOpType.faddD, needsRM                              = true),
    fpBin(FSUB_D, FALUOpType.fsubD, needsRM                              = true),
    fpBin(FMUL_D, FMACOpType.fmulD, fu                                   = FUType.FMAC, needsRM = true),
    fpBin(FDIV_D, FDivSqrtOpType.fdivD, fu                               = FUType.FDIV, needsRM = true),
    fpUn(FSQRT_D, FDivSqrtOpType.fsqrtD, fu                              = FUType.FDIV, needsRM = true),
    fpBin(FMIN_D, FALUOpType.fminD),
    fpBin(FMAX_D, FALUOpType.fmaxD),
    fpBin(FSGNJ_D, FALUOpType.fsgnjD),
    fpBin(FSGNJN_D, FALUOpType.fsgnjnD),
    fpBin(FSGNJX_D, FALUOpType.fsgnjxD),
    fpBin(FEQ_D, FALUOpType.feqD, intWen                                 = true),
    fpBin(FLE_D, FALUOpType.fleD, intWen                                 = true),
    fpBin(FLT_D, FALUOpType.fltD, intWen                                 = true),
    fpUn(FCLASS_D, FALUOpType.fclassD, intWen                            = true),
    // FMA.
    fpFMAEntry(FMADD_S, FMACOpType.fmaddS),
    fpFMAEntry(FMSUB_S, FMACOpType.fmsubS),
    fpFMAEntry(FNMSUB_S, FMACOpType.fnmsubS),
    fpFMAEntry(FNMADD_S, FMACOpType.fnmaddS),
    fpFMAEntry(FMADD_D, FMACOpType.fmaddD),
    fpFMAEntry(FMSUB_D, FMACOpType.fmsubD),
    fpFMAEntry(FNMSUB_D, FMACOpType.fnmsubD),
    fpFMAEntry(FNMADD_D, FMACOpType.fnmaddD),
    // Register moves between integer and FP registers.
    move(FMV_X_W, FCVTOpType.fmvXW, fromInteger                          = false),
    move(FMV_W_X, FCVTOpType.fmvWX, fromInteger                          = true),
    move(FMV_X_D, FCVTOpType.fmvXD, fromInteger                          = false),
    move(FMV_D_X, FCVTOpType.fmvDX, fromInteger                          = true),
    // Integer/FP conversions.
    toInt(FCVT_W_S, FCVTOpType.fcvtWS),
    toInt(FCVT_WU_S, FCVTOpType.fcvtWuS),
    toInt(FCVT_L_S, FCVTOpType.fcvtLS),
    toInt(FCVT_LU_S, FCVTOpType.fcvtLuS),
    toFP(FCVT_S_W, FCVTOpType.fcvtSW),
    toFP(FCVT_S_WU, FCVTOpType.fcvtSWu),
    toFP(FCVT_S_L, FCVTOpType.fcvtSL),
    toFP(FCVT_S_LU, FCVTOpType.fcvtSLu),
    toInt(FCVT_W_D, FCVTOpType.fcvtWD),
    toInt(FCVT_WU_D, FCVTOpType.fcvtWuD),
    toInt(FCVT_L_D, FCVTOpType.fcvtLD),
    toInt(FCVT_LU_D, FCVTOpType.fcvtLuD),
    toFP(FCVT_D_W, FCVTOpType.fcvtDW),
    toFP(FCVT_D_WU, FCVTOpType.fcvtDWu),
    toFP(FCVT_D_L, FCVTOpType.fcvtDL),
    toFP(FCVT_D_LU, FCVTOpType.fcvtDLu),
    // FP format conversions between S and D.
    fpUn(FCVT_S_D, FCVTOpType.fcvtSD, fu                                 = FUType.FCVT, needsRM = true),
    fpUn(FCVT_D_S, FCVTOpType.fcvtDS, fu                                 = FUType.FCVT, needsRM = true),
  )
}

/* Zfa scalar instructions required by RVB23. */
object ZfaDecode extends DecodeConstants with DecodeSources {
  import RISCV._

  val decodeArray: Array[(BitPat, DecodeBase)] = Array(
    entry(FLI_S, noSources, FUType.FALU, FALUOpType.fliS, imm                   = ImmType.FLI, fpWen   = true, canROBCompress = true),
    entry(FLI_D, noSources, FUType.FALU, FALUOpType.fliD, imm                   = ImmType.FLI, fpWen   = true, canROBCompress = true),
    entry(FMINM_S, floatingBinary, FUType.FALU, FALUOpType.fminmS, fpWen        = true, canROBCompress = true),
    entry(FMAXM_S, floatingBinary, FUType.FALU, FALUOpType.fmaxmS, fpWen        = true, canROBCompress = true),
    entry(FMINM_D, floatingBinary, FUType.FALU, FALUOpType.fminmD, fpWen        = true, canROBCompress = true),
    entry(FMAXM_D, floatingBinary, FUType.FALU, FALUOpType.fmaxmD, fpWen        = true, canROBCompress = true),
    entry(FLEQ_S, floatingBinary, FUType.FALU, FALUOpType.fleqS, intWen         = true, canROBCompress = true),
    entry(FLTQ_S, floatingBinary, FUType.FALU, FALUOpType.fltqS, intWen         = true, canROBCompress = true),
    entry(FLEQ_D, floatingBinary, FUType.FALU, FALUOpType.fleqD, intWen         = true, canROBCompress = true),
    entry(FLTQ_D, floatingBinary, FUType.FALU, FALUOpType.fltqD, intWen         = true, canROBCompress = true),
    entry(
      FROUND_S,
      floatingUnary,
      FUType.FCVT,
      FCVTOpType.froundS,
      fpWen                                                                     = true,
      canROBCompress                                                            = true,
      needsRoundingMode                                                         = true,
    ),
    entry(
      FROUND_D,
      floatingUnary,
      FUType.FCVT,
      FCVTOpType.froundD,
      fpWen                                                                     = true,
      canROBCompress                                                            = true,
      needsRoundingMode                                                         = true,
    ),
    entry(
      FROUNDNX_S,
      floatingUnary,
      FUType.FCVT,
      FCVTOpType.froundnxS,
      fpWen                                                                     = true,
      canROBCompress                                                            = true,
      needsRoundingMode                                                         = true,
    ),
    entry(
      FROUNDNX_D,
      floatingUnary,
      FUType.FCVT,
      FCVTOpType.froundnxD,
      fpWen                                                                     = true,
      canROBCompress                                                            = true,
      needsRoundingMode                                                         = true,
    ),
    entry(FCVTMOD_W_D, floatingUnary, FUType.FCVT, FCVTOpType.fcvtmodWD, intWen = true, canROBCompress = true),
  )
}

/* System, ordering, cache-management, Svinval, Zawrs, Zicbop and Zimop operations. */
object SystemDecode extends DecodeConstants with DecodeSources {
  import RISCV._

  val decodeArray: Array[(BitPat, DecodeBase)] = Array(
    // Zicsr: the Z immediate stores the CSR address; raw instr preserves rs1/zimm and rd for CSR execution.
    entry(
      CSRRW,
      Seq(SrcType.Integer, SrcType.Immediate, SrcType.None),
      FUType.CSR,
      CSROpType.csrrw,
      ImmType.Z,
      intWen                                                                                = true,
      waitForward                                                                           = true,
      blockBackward                                                                         = true,
    ),
    entry(
      CSRRS,
      Seq(SrcType.Integer, SrcType.Immediate, SrcType.None),
      FUType.CSR,
      CSROpType.csrrs,
      ImmType.Z,
      intWen                                                                                = true,
      waitForward                                                                           = true,
      blockBackward                                                                         = true,
    ),
    entry(
      CSRRC,
      Seq(SrcType.Integer, SrcType.Immediate, SrcType.None),
      FUType.CSR,
      CSROpType.csrrc,
      ImmType.Z,
      intWen                                                                                = true,
      waitForward                                                                           = true,
      blockBackward                                                                         = true,
    ),
    entry(
      CSRRWI,
      Seq(SrcType.Immediate, SrcType.Immediate, SrcType.None),
      FUType.CSR,
      CSROpType.csrrwi,
      ImmType.Z,
      intWen                                                                                = true,
      waitForward                                                                           = true,
      blockBackward                                                                         = true,
    ),
    entry(
      CSRRSI,
      Seq(SrcType.Immediate, SrcType.Immediate, SrcType.None),
      FUType.CSR,
      CSROpType.csrrsi,
      ImmType.Z,
      intWen                                                                                = true,
      waitForward                                                                           = true,
      blockBackward                                                                         = true,
    ),
    entry(
      CSRRCI,
      Seq(SrcType.Immediate, SrcType.Immediate, SrcType.None),
      FUType.CSR,
      CSROpType.csrrci,
      ImmType.Z,
      intWen                                                                                = true,
      waitForward                                                                           = true,
      blockBackward                                                                         = true,
    ),
    entry(ECALL, noSources, FUType.CSR, CSROpType.ecall, blockBackward                      = true, commitSelfFlush = true),
    entry(EBREAK, noSources, FUType.CSR, CSROpType.ebreak, blockBackward                    = true, commitSelfFlush = true),
    entry(
      SRET,
      noSources,
      FUType.CSR,
      CSROpType.sret,
      waitForward                                                                           = true,
      blockBackward                                                                         = true,
      commitSelfFlush                                                                       = true,
    ),
    entry(
      MRET,
      noSources,
      FUType.CSR,
      CSROpType.mret,
      waitForward                                                                           = true,
      blockBackward                                                                         = true,
      commitSelfFlush                                                                       = true,
    ),
    entry(WFI, noSources, FUType.CSR, CSROpType.wfi, waitForward                            = true, blockBackward   = true),
    entry(WRS_NTO, noSources, FUType.CSR, CSROpType.wrsNTO, blockBackward                   = true),
    entry(WRS_STO, noSources, FUType.CSR, CSROpType.wrsSTO, blockBackward                   = true),
    // Ordering and cache management.
    entry(PAUSE, noSources, FUType.Fence, FenceOpType.pause, blockBackward                  = true, commitSelfFlush = true),
    // PAUSE has the FENCE opcode shape; keep it before the generic FENCE row.
    entry(FENCE, noSources, FUType.Fence, FenceOpType.fence, blockBackward                  = true, commitSelfFlush = true),
    entry(FENCE_I, noSources, FUType.Fence, FenceOpType.fenceI, blockBackward               = true, commitSelfFlush = true),
    entry(SFENCE_VMA, integerBinary, FUType.Fence, FenceOpType.sfenceVMA, blockBackward     = true, commitSelfFlush = true),
    entry(CBO_INVAL, integerUnary, FUType.STU, LSUOpType.cboInval, ImmType.S, blockBackward = true),
    entry(CBO_CLEAN, integerUnary, FUType.STU, LSUOpType.cboClean, ImmType.S, blockBackward = true),
    entry(CBO_FLUSH, integerUnary, FUType.STU, LSUOpType.cboFlush, ImmType.S, blockBackward = true),
    entry(CBO_ZERO, integerUnary, FUType.STU, LSUOpType.cboZero, ImmType.S, blockBackward   = true),
    // Zihintntl aliases are architecturally no-ops; do not read rs2 as an operand.
    entry(NTL_P1, noSources, FUType.ALU, ALUOpType.nop),
    entry(NTL_PALL, noSources, FUType.ALU, ALUOpType.nop),
    entry(NTL_S1, noSources, FUType.ALU, ALUOpType.nop),
    entry(NTL_ALL, noSources, FUType.ALU, ALUOpType.nop),
    // Zicbop prefetch hints read the base address but do not write a register.
    entry(PREFETCH_I, integerImmediate, FUType.LDU, LSUOpType.prefetchI, ImmType.I),
    entry(PREFETCH_R, integerImmediate, FUType.LDU, LSUOpType.prefetchR, ImmType.I),
    entry(PREFETCH_W, integerImmediate, FUType.LDU, LSUOpType.prefetchW, ImmType.I),
    // Zimop.
    // Standard MOPs write zero to rd and have no architectural source dependency.
    entry(MOP_R, noSources, FUType.ALU, ALUOpType.mopR, intWen                              = true, canROBCompress  = true),
    entry(MOP_RR, noSources, FUType.ALU, ALUOpType.mopRr, intWen                            = true, canROBCompress  = true),
  )
}

/* Scalar decode table registry and consistency checks. Order defines priority: System must precede Int for Zicbop
 * ORI-shaped encodings and Zihintntl ADD aliases. Register new scalar extensions through their decodeArray here.
 */
object DecodeTables {
  val scalar: Seq[Array[(BitPat, DecodeBase)]] = Seq(
    SystemDecode.decodeArray,
    IntDecode.decodeArray,
    FPDecode.decodeArray,
    BitmanipDecode.decodeArray,
    ZfaDecode.decodeArray,
  )

  val flat: Array[(BitPat, DecodeBase)] = scalar.flatten.toArray

  require(flat.map(_._1).distinct.length == flat.length, "decode table contains duplicate patterns")

  /** Two 32-bit patterns overlap when some concrete instruction satisfies both. */
  def overlaps(a: BitPat, b: BitPat): Boolean =
    a.getWidth == b.getWidth && (((a.value ^ b.value) & a.mask & b.mask) == 0)

  /** Every overlapping row pair. Known hint/alias overlaps (NTL/ADD, PAUSE/FENCE, PREFETCH/ORI, ...) are intentional;
    * the smoke test pins the first-priority winner.
    */
  lazy val overlappingPairs: Seq[(BitPat, BitPat)] =
    for {
      i <- flat.indices
      j <- i + 1 until flat.length
      if overlaps(flat(i)._1, flat(j)._1)
    } yield (flat(i)._1, flat(j)._1)

  // Runs once per JVM when this object is first touched (elaboration/test startup).
  private val reportOverlaps: Unit =
    overlappingPairs.foreach { case (a, b) =>
      println(s"[decode] warning: overlapping patterns $a / $b")
    }
}

/* Expand 16-bit RV64C instructions into equivalent 32-bit instructions. Expansion normally belongs in the frontend
 * for PC advancement; this self-contained decoder expands within DecodeUnit before lookup. Also handles
 * mandatory RVB23U64 Zcb/Zcmop; RV32-only C.JAL is excluded.
 */
class RVCExpander extends Module {
  val io = IO(new Bundle {
    val in      = Input(UInt(16.W))
    val out     = Output(UInt(32.W))
    val illegal = Output(Bool())
  })

  val c        = io.in
  val quadrant = c(1, 0)
  val funct3   = c(15, 13)
  val isQ0     = quadrant === "b00".U
  val isQ1     = quadrant === "b01".U
  val isQ2     = quadrant === "b10".U

  def plus8(x: UInt): UInt = (x +& 8.U)(4, 0)

  val rd       = c(11, 7)
  val rs2      = c(6, 2)
  val rdPrime  = plus8(c(4, 2))
  val rs1Prime = plus8(c(9, 7))
  val x0       = 0.U(5.W)
  val imm0     = 0.U(12.W)

  def rType(opcode: Int, funct7: Int, rs2v: UInt, rs1v: UInt, funct3v: Int, rdv: UInt): UInt =
    Cat(funct7.U(7.W), rs2v(4, 0), rs1v(4, 0), funct3v.U(3.W), rdv(4, 0), opcode.U(7.W))
  def iType(opcode: Int, funct3v: Int, rdv: UInt, rs1v: UInt, imm: UInt): UInt               =
    Cat(imm(11, 0), rs1v(4, 0), funct3v.U(3.W), rdv(4, 0), opcode.U(7.W))
  def sType(opcode: Int, funct3v: Int, rs1v: UInt, rs2v: UInt, imm: UInt): UInt              =
    Cat(imm(11, 5), rs2v(4, 0), rs1v(4, 0), funct3v.U(3.W), imm(4, 0), opcode.U(7.W))
  def bType(funct3v: Int, rs1v: UInt, rs2v: UInt, imm: UInt): UInt                           =
    Cat(imm(12), imm(10, 5), rs2v(4, 0), rs1v(4, 0), funct3v.U(3.W), imm(4, 1), imm(11), "b1100011".U(7.W))
  def uType(opcode: Int, rdv: UInt, imm20: UInt): UInt                                       =
    Cat(imm20(19, 0), rdv(4, 0), opcode.U(7.W))
  def jType(rdv: UInt, imm: UInt): UInt                                                      =
    Cat(imm(20), imm(10, 1), imm(11), imm(19, 12), rdv(4, 0), "b1101111".U(7.W))

  def se6to12(x: UInt): UInt = Cat(Fill(6, x(5)), x) // Sign-extend six bits to twelve bits.

  val imm6I =
    Cat(Fill(6, c(12)), c(12), c(6, 2)) // Sign-extended CI immediate for C.ADDI, C.LI and related instructions.
  val shamt6 = Cat(c(12), c(6, 2))

  def matches16(value: Int, mask: Int): Bool = (c & mask.U(16.W)) === value.U(16.W)

  // Zcb encodings (the constants are the ratified match/mask values).
  val isCLBU   = matches16(0x8000, 0xfc03)
  val isCLHU   = matches16(0x8400, 0xfc43)
  val isCLH    = matches16(0x8440, 0xfc43)
  val isCSB    = matches16(0x8800, 0xfc03)
  val isCSH    = matches16(0x8c00, 0xfc43)
  val isCZEXTB = matches16(0x9c61, 0xfc7f)
  val isCSEXTB = matches16(0x9c65, 0xfc7f)
  val isCZEXTH = matches16(0x9c69, 0xfc7f)
  val isCSEXTH = matches16(0x9c6d, 0xfc7f)
  val isCZEXTW = matches16(0x9c71, 0xfc7f)
  val isCNOT   = matches16(0x9c75, 0xfc7f)
  val isCMUL   = matches16(0x9c41, 0xfc63)
  val isZcb    = Seq(isCLBU, isCLHU, isCLH, isCSB, isCSH, isCZEXTB, isCSEXTB, isCZEXTH, isCSEXTH, isCZEXTW, isCNOT, isCMUL)
    .reduce(_ || _)

  // Zcmop has eight fixed encodings; the baseline architectural effect is no register write.
  val isCmop = Seq(0x6081, 0x6181, 0x6281, 0x6381, 0x6481, 0x6581, 0x6681, 0x6781)
    .map(value => matches16(value, 0xffff))
    .reduce(_ || _)

  val zcbByteImm = Cat(0.U(10.W), c(5), c(6))
  val zcbHalfImm = Cat(0.U(10.W), c(5), 0.U(1.W))

  def buildZcb: UInt = MuxCase(
    0.U(32.W),
    Seq(
      isCLBU   -> iType(0x03, 4, rdPrime, rs1Prime, zcbByteImm),
      isCLHU   -> iType(0x03, 5, rdPrime, rs1Prime, zcbHalfImm),
      isCLH    -> iType(0x03, 1, rdPrime, rs1Prime, zcbHalfImm),
      isCSB    -> sType(0x23, 0, rs1Prime, rdPrime, zcbByteImm),
      isCSH    -> sType(0x23, 1, rs1Prime, rdPrime, zcbHalfImm),
      isCZEXTB -> iType(0x13, 7, rs1Prime, rs1Prime, 0x0ff.U(12.W)),
      isCSEXTB -> iType(0x13, 1, rs1Prime, rs1Prime, 0x604.U(12.W)),
      isCZEXTH -> rType(0x3b, 0x04, 0.U(5.W), rs1Prime, 4, rs1Prime),
      isCSEXTH -> iType(0x13, 1, rs1Prime, rs1Prime, 0x605.U(12.W)),
      isCZEXTW -> rType(0x3b, 0x04, 0.U(5.W), rs1Prime, 0, rs1Prime),
      isCNOT   -> iType(0x13, 4, rs1Prime, rs1Prime, 0xfff.U(12.W)),
      isCMUL   -> rType(0x33, 0x01, rdPrime, rs1Prime, 0, rs1Prime),
    ),
  )

  def buildQ0: UInt = {
    val offLwSw = Cat(0.U(5.W), c(5), c(12, 10), c(6), 0.U(2.W))
    val offLdSd = Cat(0.U(4.W), c(6, 5), c(12, 10), 0.U(3.W))
    MuxCase(
      0.U(32.W),
      Seq(
        (funct3 === "b000".U) -> iType(
          0x13,
          0,
          rdPrime,
          2.U(5.W),
          Cat(0.U(2.W), c(10, 7), c(12, 11), c(5), c(6), 0.U(2.W)),
        ),
        (funct3 === "b001".U) -> iType(0x07, 3, rdPrime, rs1Prime, Cat(0.U(4.W), c(6, 5), c(12, 10), 0.U(3.W))),
        (funct3 === "b010".U) -> iType(0x03, 2, rdPrime, rs1Prime, offLwSw),
        (funct3 === "b011".U) -> iType(0x03, 3, rdPrime, rs1Prime, offLdSd),
        (funct3 === "b101".U) -> sType(0x27, 3, rs1Prime, rdPrime, offLdSd),
        (funct3 === "b110".U) -> sType(0x23, 2, rs1Prime, rdPrime, offLwSw),
        (funct3 === "b111".U) -> sType(0x23, 3, rs1Prime, rdPrime, offLdSd),
      ),
    )
  }

  def buildQ1: UInt = {
    val sub      = c(6, 5)
    val miscALU  = MuxCase(
      0.U(32.W),
      Seq(
        (c(11, 10) === "b00".U)                                     -> iType(0x13, 5, rs1Prime, rs1Prime, Cat(0.U(6.W), shamt6)),
        (c(11, 10) === "b01".U)                                     -> iType(0x13, 5, rs1Prime, rs1Prime, Cat("b010000".U(6.W), shamt6)),
        (c(11, 10) === "b10".U)                                     -> iType(0x13, 7, rs1Prime, rs1Prime, imm6I),
        (c(11, 10) === "b11".U && c(12) === 0.U && sub === "b00".U) -> rType(
          0x33,
          0x20,
          rdPrime,
          rs1Prime,
          0,
          rs1Prime,
        ),
        (c(11, 10) === "b11".U && c(12) === 0.U && sub === "b01".U) -> rType(
          0x33,
          0x00,
          rdPrime,
          rs1Prime,
          4,
          rs1Prime,
        ),
        (c(11, 10) === "b11".U && c(12) === 0.U && sub === "b10".U) -> rType(
          0x33,
          0x00,
          rdPrime,
          rs1Prime,
          6,
          rs1Prime,
        ),
        (c(11, 10) === "b11".U && c(12) === 0.U && sub === "b11".U) -> rType(
          0x33,
          0x00,
          rdPrime,
          rs1Prime,
          7,
          rs1Prime,
        ),
        (c(11, 10) === "b11".U && c(12) === 1.U && sub === "b00".U) -> rType(
          0x3b,
          0x20,
          rdPrime,
          rs1Prime,
          0,
          rs1Prime,
        ),
        (c(11, 10) === "b11".U && c(12) === 1.U && sub === "b01".U) -> rType(0x3b, 0x00, rdPrime, rs1Prime, 0, rs1Prime),
      ),
    )
    val addi16sp = iType(0x13, 0, 2.U(5.W), 2.U(5.W), Cat(Fill(2, c(12)), c(12), c(4, 3), c(5), c(2), c(6), 0.U(4.W)))
    val luiImm20 = Cat(Fill(14, c(12)), c(12), c(6, 2))
    val cjImm    = Cat(c(12), c(8), c(10, 9), c(6), c(7), c(2), c(11), c(5, 3), 0.U(1.W))
    val cbImm    = Cat(Fill(4, c(12)), c(12), c(6, 5), c(2), c(11, 10), c(4, 3), 0.U(1.W))
    MuxCase(
      iType(0x13, 0, rd, rd, imm6I),
      Seq(
        (funct3 === "b001".U)               -> iType(0x1b, 0, rd, rd, imm6I),
        (funct3 === "b010".U)               -> iType(0x13, 0, rd, x0, imm6I),
        (funct3 === "b011".U && rd === 2.U) -> addi16sp,
        (funct3 === "b011".U)               -> uType(0x37, rd, luiImm20),
        (funct3 === "b100".U)               -> miscALU,
        (funct3 === "b101".U)               -> jType(x0, Cat(Fill(9, cjImm(11)), cjImm)),
        (funct3 === "b110".U)               -> bType(0, rs1Prime, x0, cbImm),
        (funct3 === "b111".U)               -> bType(1, rs1Prime, x0, cbImm),
      ),
    )
  }

  def buildQ2: UInt = {
    val fldsp     = iType(0x07, 3, rd, 2.U(5.W), Cat(0.U(3.W), c(4, 2), c(12), c(6, 5), 0.U(3.W)))
    val lwsp      = iType(0x03, 2, rd, 2.U(5.W), Cat(0.U(4.W), c(3, 2), c(12), c(6, 4), 0.U(2.W)))
    val ldsp      = iType(0x03, 3, rd, 2.U(5.W), Cat(0.U(3.W), c(4, 2), c(12), c(6, 5), 0.U(3.W)))
    val fsdsp     = sType(0x27, 3, 2.U(5.W), rs2, Cat(0.U(3.W), c(9, 7), c(12, 10), 0.U(3.W)))
    val swsp      = sType(0x23, 2, 2.U(5.W), rs2, Cat(0.U(4.W), c(8, 7), c(12, 9), 0.U(2.W)))
    val sdsp      = sType(0x23, 3, 2.U(5.W), rs2, Cat(0.U(3.W), c(9, 7), c(12, 10), 0.U(3.W)))
    val jrMv      = MuxCase(
      rType(0x33, 0x00, rs2, x0, 0, rd),
      Seq(
        (rs2 === 0.U) -> iType(0x67, 0, x0, rd, imm0)
      ),
    )
    val ebreakAdd = MuxCase(
      rType(0x33, 0x00, rs2, rd, 0, rd),
      Seq(
        ((rs2 === 0.U) && (rd === 0.U)) -> "b00000000000100000000000001110011".U(32.W),
        ((rs2 === 0.U) && (rd =/= 0.U)) -> iType(0x67, 0, 1.U(5.W), rd, imm0),
      ),
    )
    MuxCase(
      iType(0x13, 1, rd, rd, Cat(0.U(6.W), shamt6)),
      Seq(
        (funct3 === "b001".U)                  -> fldsp,
        (funct3 === "b010".U)                  -> lwsp,
        (funct3 === "b011".U)                  -> ldsp,
        (funct3 === "b100".U && c(12) === 0.U) -> jrMv,
        (funct3 === "b100".U)                  -> ebreakAdd,
        (funct3 === "b101".U)                  -> fsdsp,
        (funct3 === "b110".U)                  -> swsp,
        (funct3 === "b111".U)                  -> sdsp,
      ),
    )
  }

  // Reserved/Zcb encodings: Q0 funct3=100; Q1 C.ADDIW/C.LUI rd=0; Q2 C.LWSP/C.LDSP rd=0 and C.JR rs1=0.
  // Q0 funct3=000 is C.ADDI4SPN; an all-zero nzuimm is reserved.
  val q0ImmZero       = (c(12, 11) === 0.U) && (c(10, 7) === 0.U) && (c(6) === 0.U) && (c(5) === 0.U)
  val addi16spImmZero = (rd === 2.U) && (c(12) === 0.U) && (c(6, 2) === 0.U)
  val illegalQ1       = isQ1 && (
    ((funct3 === "b001".U) && (rd === 0.U)) ||
      ((funct3 === "b011".U) && ((rd === 0.U) || addi16spImmZero))
  )
  val illegalQ2       = isQ2 && (((funct3 === "b010".U) && (rd === 0.U)) ||
    ((funct3 === "b011".U) && (rd === 0.U)) ||
    ((funct3 === "b100".U) && (c(12) === 0.U) && (rs2 === 0.U) && (rd === 0.U)))

  // Zcb occupies the otherwise-reserved funct3=100 spaces in Q0/Q1.
  val correctedIllegalQ0 = isQ0 && (((funct3 === "b100".U) && !isZcb) || ((funct3 === "b000".U) && q0ImmZero))
  val cmopExpansion      = iType(0x13, 0, 0.U(5.W), 0.U(5.W), 0.U(12.W))

  io.out     := MuxCase(
    0.U(32.W),
    Seq(isZcb -> buildZcb, isCmop -> cmopExpansion, isQ0 -> buildQ0, isQ1 -> buildQ1, isQ2 -> buildQ2),
  )
  io.illegal := !(isQ0 || isQ1 || isQ2) || correctedIllegalQ0 || illegalQ1 || illegalQ2
}

/* Decode unit IO. */
class DecodeUnitEnqIO(val params: BundleParams = BundleParams()) extends Bundle {
  // Frontend instructions may still be compressed; the low 16 bits then contain the instruction.
  val ctrlFlow = Input(new InstPacket)
  // CSR supplies stable state predicates; address/privilege checks stay in CSR execution.
  val fromCSR  = Input(new CSRDecodeState)
}

class DecodeUnitDeqIO(val params: BundleParams = BundleParams()) extends Bundle {
  val decodedInst = Output(new DecodedInst(params))
}

class DecodeUnitIO(val params: BundleParams = BundleParams()) extends Bundle {
  val enq = new DecodeUnitEnqIO(params)
  val deq = new DecodeUnitDeqIO(params)
}

/* Scalar RVB23 decode unit: table assembly, lookup and derived controls, following XiangShan DecodeUnit without
 * vector, multi-uop, virtualization or debug support.
 */
class DecodeUnit(val params: BundleParams = BundleParams()) extends Module {
  require(params.xlen == 64, "RVB23 is defined only for RV64")
  require(params.instructionWidth == 32, "the scalar decoder consumes 32-bit instructions")
  require(params.logicalRegWidth == 5, "RISC-V register fields are five bits wide")
  require(params.numSrc >= 3, "the scalar decoder exposes three source slots")

  val io = IO(new DecodeUnitIO(params))

  val ctrlFlow     = io.enq.ctrlFlow
  val isCompressed = ctrlFlow.inst(1, 0) =/= "b11".U

  // Expand compressed instructions; use the raw 32-bit word otherwise.
  val rvc = Module(new RVCExpander)
  rvc.io.in := ctrlFlow.inst(15, 0)
  val instruction = Mux(isCompressed, rvc.io.out, ctrlFlow.inst)

  val decodeTable: Array[(BitPat, DecodeBase)] = DecodeTables.flat

  val table: Array[(BitPat, List[BitPat])] =
    decodeTable.map { case (pat, row) => (pat, row.generate()) }
  val default                              = DecodeColumns.defaults.toList
  val columnWidths: Seq[Int]               = DecodeColumns.widths
  require(default.length == columnWidths.length, "decode default column count mismatch")
  require(table.forall(_._2.length == default.length), "decode table column count mismatch")

  /* Column-wise priority mux lookup, equivalent to Rocket DecodeLogic without a Rocket dependency. */
  def decodeColumns(addr: UInt): List[UInt] = {
    val matches = table.map { case (pat, _) => pat === addr }
    columnWidths.zipWithIndex.map { case (width, col) =>
      val defaultCell = default(col)
      MuxCase(
        defaultCell.value.U(width.W),
        table.indices.map(row => matches(row) -> table(row)._2(col).value.U(width.W)),
      )
    }.toList
  }

  val cols                       = decodeColumns(instruction)
  def col(name:    String): UInt = cols(DecodeColumns.index(name))
  def colBit(name: String): Bool = col(name)(0)

  val fuType            = col("fuType")
  val fuOpType          = col("fuOpType")
  val intWen            = colBit("intWen")
  val fpWen             = colBit("fpWen")
  val rowIllegal        = colBit("isIllegal")
  val blockBackward     = colBit("blockBackward")
  val commitSelfFlush   = colBit("commitSelfFlush")
  val canROBCompress    = colBit("canROBCompress")
  val waitForward       = colBit("waitForward")
  val needsRoundingMode = colBit("needsRoundingMode")
  val immType           = col("immType")

  // Pack only encoded immediate bits; execution uses ImmPacking.extend for sign/zero extension.
  // CSR zimm remains in logicalSrc(0) and raw instr; do not add duplicate pipeline fields.
  val imm = ImmPacking.pack(instruction, immType)

  val decoded = Wire(new DecodedInst(params))
  decoded := 0.U.asTypeOf(new DecodedInst(params))

  // Preserve identity metadata even for illegal instructions.
  decoded.instr                := Mux(isCompressed, Cat(0.U(16.W), ctrlFlow.inst(15, 0)), ctrlFlow.inst)
  decoded.fetchFaultSecondHalf := ctrlFlow.except =/= ansercore.frontend.FrontendExcept.none && !isCompressed && ctrlFlow.endOffset === 0.U
  decoded.lastIsRVC            := isCompressed
  decoded.retireCount          := 1.U
  decoded.commitFTQOffset      := ctrlFlow.endOffset
  decoded.ftqPtr               := ctrlFlow.ftqPtr
  decoded.ftqOffset            := ctrlFlow.endOffset
  decoded.isLastInFTQEntry     := ctrlFlow.isLastInFetchBlock

  decoded.fuType          := fuType
  decoded.fuOpType        := fuOpType
  // x0 is architecturally immutable. Suppress the rename/writeback request for
  // alu instructions targeting x0 (including Zimop's defined write-zero result).
  decoded.intWen          := intWen && (instruction(11, 7) =/= 0.U)
  decoded.fpWen           := fpWen
  decoded.waitForward     := waitForward
  decoded.blockBackward   := blockBackward
  decoded.commitSelfFlush := commitSelfFlush
  decoded.canROBCompress  := canROBCompress
  decoded.immType         := immType
  decoded.imm             := imm

  // Derive commitType from fuType without a table column.
  decoded.commitType := MuxCase(
    CommitType.Normal.U,
    Seq(
      (fuType === FUType.LDU.U)   -> CommitType.Load.U,
      (fuType === FUType.STU.U)   -> CommitType.Store.U,
      (fuType === FUType.MOU.U)   -> CommitType.Atomic.U,
      (fuType === FUType.Fence.U) -> CommitType.Fence.U,
      (fuType === FUType.JMP.U)   -> CommitType.Redirect.U,
      (fuType === FUType.BRH.U)   -> CommitType.Redirect.U,
    ),
  )

  // Logical register indices come from the expanded 32-bit instruction.
  decoded.logicalSrc(0) := instruction(19, 15)
  decoded.logicalSrc(1) := instruction(24, 20)
  decoded.logicalSrc(2) := instruction(31, 27)
  for (slot <- 3 until params.numSrc) {
    decoded.logicalSrc(slot) := 0.U
  }
  decoded.logicalDest   := instruction(11, 7)
  for (slot <- 0 until 3) {
    decoded.srcType(slot) := col(s"src$slot")
  }
  for (slot <- 3 until params.numSrc) {
    decoded.srcType(slot) := 0.U
  }

  val usesFloatingState = fpWen || (0 until 3).map(slot => SrcType.isFloating(col(s"src$slot"))).reduce(_ || _)
  val reservedRM        = instruction(14, 12) === 5.U || instruction(14, 12) === 6.U
  val illegalRM         = needsRoundingMode && (
    reservedRM || (instruction(14, 12) === 7.U && io.enq.fromCSR.frmIllegal)
  )
  val csrStateIllegal   =
    (usesFloatingState && io.enq.fromCSR.fsOff) ||
      illegalRM ||
      (fuType === FUType.CSR.U && fuOpType === CSROpType.wfi && io.enq.fromCSR.wfiIllegal) ||
      (fuType === FUType.CSR.U && fuOpType === CSROpType.wrsNTO && io.enq.fromCSR.wrsNTOIllegal) ||
      (fuType === FUType.CSR.U && fuOpType === CSROpType.sret && io.enq.fromCSR.sretIllegal) ||
      (fuType === FUType.CSR.U && fuOpType === CSROpType.mret && io.enq.fromCSR.mretIllegal) ||
      (fuType === FUType.Fence.U && fuOpType === FenceOpType.sfenceVMA && io.enq.fromCSR.sfenceVMAIllegal) ||
      ((RISCV.CBO_ZERO === instruction) && io.enq.fromCSR.cboZeroIllegal) ||
      (((RISCV.CBO_CLEAN === instruction) || (RISCV.CBO_FLUSH === instruction)) &&
        io.enq.fromCSR.cboCleanFlushIllegal) ||
      ((RISCV.CBO_INVAL === instruction) && io.enq.fromCSR.cboInvalIllegal)

  // Illegal conditions: no table match, failed compressed expansion or disallowed CSR/privilege state.
  val illegal        = rowIllegal || (isCompressed && rvc.io.illegal) || csrStateIllegal
  val illegalMask    = (BigInt(1) << DecodeExceptionBits.IllegalInstruction).U(params.exceptionBits.W)
  val fetchException = Mux(
    ctrlFlow.except === ansercore.frontend.FrontendExcept.pageFault,
    (BigInt(1) << DecodeExceptionBits.FetchPageFault).U(params.exceptionBits.W),
    Mux(
      ctrlFlow.except === ansercore.frontend.FrontendExcept.accessFault,
      (BigInt(1) << DecodeExceptionBits.FetchAccessFault).U(params.exceptionBits.W),
      0.U(params.exceptionBits.W),
    ),
  )
  decoded.exceptionBits := fetchException | Mux(illegal, illegalMask, 0.U(params.exceptionBits.W))
  decoded.isMove        := (BitPat("b000000000000?????000?????0010011") === instruction) &&
    (instruction(11, 7) =/= 0.U) && !decoded.hasException

  io.deq.decodedInst := decoded
}
