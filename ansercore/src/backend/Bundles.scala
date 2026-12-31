// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend

import ansercore.backend.BackendParameters.ftqParameters

import ansercore.frontend.ftq.FTQPtr

import chisel3._
import chisel3.util._

/** Bundles shared by the scalar backend pipeline.
  *
  * FTQ identities and dimensions come from the shared frontend definitions. Execution and retirement metadata remain
  * backend-owned pipeline contracts.
  */
object Bundles {
  private def widthFor(size: Int): Int = math.max(1, log2Ceil(size))

  /** Hardware widths and capacities used by bundles. Keeping them in one record prevents producers and consumers from
    * silently choosing different widths for the same field.
    */
  final case class BundleParams(
    /** Integer datapath width. */
    xlen:                    Int       = 64,
    /** Width of reconstructed PCs and redirect targets. */
    pcWidth:                 Int       = 64,
    /** Encoded instruction width. */
    instructionWidth:        Int       = 32,
    /** Number of register-like source operands. */
    numSrc:                  Int       = 3,
    /** Integer source slots per lane; scalar int instructions have at most 2. */
    numIntSrc:               Int       = 2,
    /** FP source slots per lane; only FP FMA needs 3 (numSrc defaults to 3). */
    numFPSrc:                Int       = 3,
    /** Instructions grouped in one frontend block. */
    fetchWidth:              Int       = ansercore.backend.BackendParameters.decodeWidth,
    /** Halfword slots per frontend fetch block. */
    predictWidth:            Int       = ansercore.backend.BackendParameters.fetchBlockNumSlots,
    /** Number of entries in the fetch target queue. */
    ftqEntries:              Int       = ansercore.backend.BackendParameters.ftqEntries,
    /** Logical register index width. */
    logicalRegWidth:         Int       = 5,
    /** Physical register index width after rename. */
    physicalRegWidth:        Int       = 8,
    /** ROB sequence index width. */
    robIndexWidth:           Int       = 8,
    /** Issue-queue and memory-queue index width. */
    queueIndexWidth:         Int       = 8,
    /** Number of independently represented exception bits. */
    exceptionBits:           Int       = 16,
    /** Rename width used to encode instruction size metadata. */
    renameWidth:             Int       = ansercore.backend.BackendParameters.decodeWidth,
    commitWidth:             Int       = 4,
    /** Number of load-pipeline dependency slots per source. */
    loadPipelineWidth:       Int       = 2,
    /** Bits per load dependency slot. */
    loadDependencyWidth:     Int       = 2,
    /** Maximum execution latency represented by busy tables. */
    maxLatency:              Int       = 16,
    /** Maximum execution units addressable by a source code. */
    maxEXUCount:             Int       = 16,
    /** Maximum number of replicated wakeup destinations. */
    maxWakeupCopies:         Int       = 2,
    /** Integer RegCache entries. */
    intRegCacheEntries:      Int       = 16,
    uop:                     UopParams = UopParams(),
    /** Elaborate the integer RegCache data/tag path. */
    enableRegCache:          Boolean   = false,
    /** Coordinate all read ports for requests denied at least seven times. */
    enableReadRetryPriority: Boolean   = true,
    /** Elaborate per-IQ occupancy and issue counters; disabled outputs remain zero. */
    enableIssuePerf:         Boolean   = false,
  ) {
    require(xlen > 0, "xlen must be positive")
    require(pcWidth > 0, "pcWidth must be positive")
    require(instructionWidth > 0, "instructionWidth must be positive")
    require(numSrc > 0, "numSrc must be positive")
    require(numIntSrc > 0 && numIntSrc <= numSrc, "numIntSrc must be in (0, numSrc]")
    require(numFPSrc > 0 && numFPSrc <= numSrc, "numFPSrc must be in (0, numSrc]")
    require(fetchWidth > 0, "fetchWidth must be positive")
    require(predictWidth >= fetchWidth, "predictWidth must cover at least one slot per fetch lane")
    require(ftqEntries == ansercore.backend.BackendParameters.ftqEntries, "FTQ depth must match the shared interface")
    require(
      predictWidth == ansercore.backend.BackendParameters.fetchBlockNumSlots,
      "fetch slots must match the shared interface",
    )
    require(logicalRegWidth > 0 && physicalRegWidth > 0, "register widths must be positive")
    require(robIndexWidth > 0 && queueIndexWidth > 0, "queue widths must be positive")
    require(exceptionBits > 0, "exception width must be positive")
    require(renameWidth > 0, "rename capacity must be positive")
    require(
      loadPipelineWidth > 0 && loadDependencyWidth >= 2,
      "load dependency dimensions must provide two reason bits",
    )
    require(maxLatency > 0, "maximum latency must be positive")
    require(maxEXUCount > 0 && maxWakeupCopies >= 0, "execution-unit parameters are invalid")
    require(intRegCacheEntries > 0, "integer RegCache size must be positive")

    /** Width of the FTQ pointer value field. */
    def ftqPtrWidth: Int = widthFor(ftqEntries)

    /** Width of the FTQ entry offset field. */
    def ftqOffsetWidth: Int = widthFor(predictWidth)

    /** Total RegCache entries. */
    def regCacheEntries: Int = intRegCacheEntries

    /** Global RegCache index width. */
    def regCacheIndexWidth: Int = widthFor(regCacheEntries)
  }

  /** Static execution-unit properties. numRegSrc and wbPathNum determine nested field dimensions and must match on both
    * sides of the execution-unit boundary.
    */
  final case class ExecutionUnitParams(
    /** Stable execution-unit identifier. */
    exuIdx:         Int     = 0,
    /** Number of source values read before execution. */
    numRegSrc:      Int     = 3,
    /** Number of data paths that can write back. */
    wbPathNum:      Int     = 1,
    /** Maximum source width accepted by the unit. */
    srcDataWidth:   Int     = 64,
    /** Maximum result width produced by the unit. */
    destDataWidth:  Int     = 64,
    /** Unit has an integer-register destination. */
    writesInteger:  Boolean = true,
    /** Unit has a floating-point destination. */
    writesFloating: Boolean = false,
    /** Unit can resolve a control-flow instruction. */
    hasBranch:      Boolean = false,
    /** Unit can execute a load. */
    hasLoad:        Boolean = false,
    /** Unit can execute a store. */
    hasStore:       Boolean = false,
    /** Unit can emit a redirect. */
    hasRedirect:    Boolean = false,
    /** Certain integer latency used by scheduling. */
    intLatency:     Int     = 1,
    /** Certain floating-point latency used by scheduling. */
    fpLatency:      Int     = 3,
  ) {
    require(exuIdx >= 0, "exuIdx must be non-negative")
    require(numRegSrc > 0 && wbPathNum > 0, "execution-unit dimensions must be positive")
    require(srcDataWidth > 0 && destDataWidth > 0, "execution-unit data widths must be positive")
    require(intLatency > 0 && fpLatency > 0, "execution-unit latencies must be positive")
  }

  /** Issue-queue properties affecting one-hot and wakeup fields. wakeupSourceEXUIdx uses local positions in the encoded
    * source field, not a global one-hot hardware field; encoding and decoding must use the same order.
    */
  final case class IssueQueueParams(
    /** Number of entries represented by the address one-hot. */
    numEntries:         Int      = 16,
    /** Execution units that can wake this queue. */
    wakeupSourceEXUIdx: Seq[Int] = Seq.empty,
  ) {
    require(numEntries > 0, "numEntries must be positive")
    require(wakeupSourceEXUIdx.forall(_ >= 0), "execution-unit indices must be non-negative")
  }

  object SrcType {
    val Width     = 2
    val Integer   = 0
    val Floating  = 1
    val Immediate = 2
    val None      = 3

    def apply(): UInt = UInt(Width.W)

    def isInteger(source: UInt): Bool = source === Integer.U

    def isFloating(source: UInt): Bool = source === Floating.U

    def isRegister(source: UInt): Bool = isInteger(source) || isFloating(source)
  }

  object SourceState {
    val Width   = 1
    val Ready   = 0
    val Waiting = 1

    def apply(): UInt = UInt(Width.W)

    def isReady(state: UInt): Bool = state === Ready.U
  }

  /* Operand source at dequeue. Bit 3 marks a PRF source requiring a physical read port; RegCache uses its own encoding.
   * other bits select the datum. The encoding follows the scalar backend reference so IQ and DataPath agree on
   * decay order.
   */
  object DataSource {
    val Width = 4
    val Zero  = 0

    /** Combinational forwarding from the producer EXU's current output, used when an IQ entry issues on its wakeup
      * cycle. EXUInputPipe registers the BypassNetwork-to-EXU boundary to break combinational loops.
      */
    val Forward      = 1
    val Bypass       = 2
    val Immediate    = 4
    val RegCache     = 6
    val RegisterFile = 8

    /** Legacy names kept for the decode-side helper below. */
    val Constant = Zero

    def apply(): UInt = UInt(Width.W)

    def readReg(source:      UInt): Bool = source(3)
    def readRegOH(source:    UInt): Bool = source === RegisterFile.U
    def readRegCache(source: UInt): Bool = source === RegCache.U
    def readForward(source:  UInt): Bool = source === Forward.U
    def readBypass(source:   UInt): Bool = source === Bypass.U
    def readImm(source:      UInt): Bool = source === Immediate.U
    def readZero(source:     UInt): Bool = source === Zero.U
  }

  /* Functional-unit class of an instruction. Like XiangShan's scalar FUType, each real class owns one bit and zero
   * is reserved for the decode default. Class predicates use OR reductions; the pair (fuType, fuOpType) identifies
   * an operation.
   */
  object FUType {
    private def oneHot(bit: Int): Int = 1 << bit

    // Integer / control.  Names intentionally stay short and functional-unit oriented.
    val JMP   = oneHot(0)
    val BRH   = oneHot(1)
    val CSR   = oneHot(2)
    val ALU   = oneHot(3)
    val MUL   = oneHot(4)
    val DIV   = oneHot(5)
    val Fence = oneHot(6)
    val BKU   = oneHot(7)

    // Floating point.
    val FALU = oneHot(8)
    val FMAC = oneHot(9)
    val FCVT = oneHot(10)
    val FDIV = oneHot(11)

    // Load / store / atomic.  ldu/stu/mou match the XiangShan abbreviations.
    val LDU = oneHot(12)
    val STU = oneHot(13)
    val MOU = oneHot(14)

    /** Zero is the invalid/default table row, not a functional unit. */
    val Other       = 0
    val MemberCount = 15
    val Width       = MemberCount

    def apply(): UInt = UInt(Width.W)

    private def isAny(fuType: UInt, values: Int*): Bool =
      values.map(value => fuType(Integer.numberOfTrailingZeros(value))).foldLeft(false.B)(_ || _)

    def isMemory(fuType: UInt): Bool = isAny(fuType, LDU, STU, MOU)

    def isLoadStore(fuType: UInt): Bool = isAny(fuType, LDU, STU)

    def isLoad(fuType: UInt): Bool = isAny(fuType, LDU)

    def isStore(fuType: UInt): Bool = isAny(fuType, STU)

    def isAtomic(fuType: UInt): Bool = isAny(fuType, MOU)

    def isAMO(fuType: UInt): Bool = isAtomic(fuType)

    // Control flow covers both jumps and conditional branches.
    def isControlFlow(fuType: UInt): Bool = isAny(fuType, JMP, BRH)

    def isJump(fuType: UInt): Bool = isAny(fuType, JMP)

    def isBRH(fuType: UInt): Bool = isAny(fuType, BRH)

    def isFence(fuType: UInt): Bool = isAny(fuType, Fence)

    def isCSR(fuType: UInt): Bool = isAny(fuType, CSR)

    def isALU(fuType: UInt): Bool = isAny(fuType, ALU)

    def isBKU(fuType: UInt): Bool = isAny(fuType, BKU)

    def isFArith(fuType: UInt): Bool = isAny(fuType, FALU, FMAC, FCVT, FDIV)

    def isDivSqrt(fuType: UInt): Bool = isAny(fuType, DIV, FDIV)
  }

  /* Shared micro-op field, with operation values grouped by functional unit. Values restart in each group, as in
   * XiangShan's operation objects. Consumers must match both fuType and fuOpType. Nine bits leave room for future
   * RVB23 subfields without changing bundle width.
   */
  object FUOpType {
    val Width = 9

    def apply(): UInt = UInt(Width.W)

    def X: BitPat     = BitPat("b1_1111_1111")
    def invalid: UInt = "b1_1111_1111".U

    /** Match the complete operation identity, never the group-local opcode alone. */
    def is(fuType: UInt, op: UInt, expectedFUType: Int, expectedOp: UInt): Bool =
      (fuType === expectedFUType.U(FUType.Width.W)) && (op === expectedOp)
  }

  /* Integer ALU, shift and upper-immediate operations. */
  object ALUOpType {
    // [6:4] selects the operation family; low bits select the operation.
    def sll = "b000_0001".U
    def srl = "b000_0101".U
    def sra = "b000_0111".U

    def addw = "b001_0000".U
    def subw = "b001_0010".U
    def sllw = "b001_1000".U
    def srlw = "b001_1001".U
    def sraw = "b001_1010".U

    def add  = "b010_0001".U
    def sub  = "b011_0000".U
    def sltu = "b011_0001".U
    def slt  = "b011_0010".U

    def and = "b100_0000".U
    def or  = "b100_0010".U
    def xor = "b100_0100".U

    // Register/immediate forms execute the same operation; SrcType selects operand 2.
    def slli  = sll
    def srli  = srl
    def srai  = sra
    def slliw = sllw
    def srliw = srlw
    def sraiw = sraw

    def lui   = "b110_0000".U
    def auipc = "b110_0010".U
    def nop   = "b111_0000".U
    def mopR  = "b111_0001".U
    def mopRr = "b111_0010".U

    def apply(): UInt = UInt(FUOpType.Width.W)
  }

  /* Integer multiply/divide operations share an encoded subspace, distinguished by FUType. Bit 4 separates divide
   * from multiply; low bits retain the operation shape, following XiangShan's MDUOpType.
   */
  object MDUOpType {
    // [4] divide, [2] word operation; divide [1] unsigned, [0] remainder.
    def mul    = "b00000".U
    def mulh   = "b00001".U
    def mulhsu = "b00010".U
    def mulhu  = "b00011".U
    def mulw   = "b00100".U

    def div   = "b10000".U
    def rem   = "b10001".U
    def divu  = "b10010".U
    def remu  = "b10011".U
    def divw  = "b10100".U
    def remw  = "b10101".U
    def divuw = "b10110".U
    def remuw = "b10111".U

    def apply(): UInt = UInt(FUOpType.Width.W)

    def isMul(op:       UInt): Bool = !op(4)
    def isDiv(op:       UInt): Bool = op(4)
    def isSignedDiv(op: UInt): Bool = isDiv(op) && !op(1)
    def isWord(op:      UInt): Bool = op(2)
  }

  /** Compatibility views used by decode tables; the canonical group is MDUOpType. */
  object MULOpType {
    def mul    = MDUOpType.mul
    def mulh   = MDUOpType.mulh
    def mulhsu = MDUOpType.mulhsu
    def mulhu  = MDUOpType.mulhu
    def mulw   = MDUOpType.mulw

    def apply(): UInt = MDUOpType()
  }

  object DIVOpType {
    def div   = MDUOpType.div
    def divu  = MDUOpType.divu
    def rem   = MDUOpType.rem
    def remu  = MDUOpType.remu
    def divw  = MDUOpType.divw
    def divuw = MDUOpType.divuw
    def remw  = MDUOpType.remw
    def remuw = MDUOpType.remuw

    def apply(): UInt = MDUOpType()
  }

  /* Unconditional jumps. */
  object JumpOpType {
    def jal  = "b00".U
    def jalr = "b01".U

    def apply(): UInt = UInt(FUOpType.Width.W)
  }

  /* Conditional branches. */
  object BRUOpType {
    // [3:1] comparison kind; [0] inverts the branch condition.
    def beq  = "b000_000".U
    def bne  = "b000_001".U
    def blt  = "b000_100".U
    def bge  = "b000_101".U
    def bltu = "b001_000".U
    def bgeu = "b001_001".U

    def isInvert(op: UInt): Bool = op(0)
    def cmpType(op:  UInt): UInt = op(3, 1)

    def apply(): UInt = UInt(FUOpType.Width.W)
  }

  /* CSR, privileged and Zimop operations. */
  object CSROpType {
    // CSR accesses preserve funct3 in [2:0]; [2] therefore means immediate.
    def csrrw  = "b001_001".U
    def csrrs  = "b001_010".U
    def csrrc  = "b001_011".U
    def csrrwi = "b001_101".U
    def csrrsi = "b001_110".U
    def csrrci = "b001_111".U

    def ecall  = "b100_000".U
    def ebreak = "b100_001".U
    def wrsNTO = "b100_010".U
    def wrsSTO = "b100_011".U
    def sret   = "b100_100".U
    def mret   = "b100_101".U
    def wfi    = "b100_110".U

    def isCSRAccess(op: UInt): Bool = op(3)
    def needImm(op:     UInt): Bool = op(2)
    def csrCmd(op:      UInt): UInt = op(1, 0)

    def apply(): UInt = UInt(FUOpType.Width.W)
  }

  /* Fence and TLB operations. */
  object FenceOpType {
    def fence     = "b10000".U
    def sfenceVMA = "b10001".U
    def fenceI    = "b10010".U
    def pause     = "b10100".U

    def apply(): UInt = UInt(FUOpType.Width.W)
  }

  /* Loads, stores, atomics, cache management and prefetch. Each FUType subgroup starts at zero; lh and sh may
   * share an opcode because ldu and stu distinguish them.
   */
  object LSUOpType {
    // ldu: [1:0] is access size, [2] unsigned; floating loads use [4].
    def lb  = "b0_0000".U
    def lh  = "b0_0001".U
    def lw  = "b0_0010".U
    def ld  = "b0_0011".U
    def lbu = "b0_0100".U
    def lhu = "b0_0101".U
    def lwu = "b0_0110".U
    def flh = "b1_0001".U
    def flw = "b1_0010".U
    def fld = "b1_0011".U

    // Software prefetch keeps the hint kind in [1:0].
    def prefetchI = "b0_1000".U
    def prefetchR = "b0_1001".U
    def prefetchW = "b0_1010".U

    // stu: integer stores reuse the size encoding; floating stores use [4].
    def sb  = "b0_0000".U
    def sh  = "b0_0001".U
    def sw  = "b0_0010".U
    def sd  = "b0_0011".U
    def fsh = "b1_0001".U
    def fsw = "b1_0010".U
    def fsd = "b1_0011".U

    def cboZero  = "b0_0111".U
    def cboClean = "b0_1100".U
    def cboFlush = "b0_1101".U
    def cboInval = "b0_1110".U

    // mou: [1:0] is access size; [5:2] selects LR/SC/AMO operation.
    def lrW      = "b000010".U
    def scW      = "b000110".U
    def amoswapW = "b001010".U
    def amoaddW  = "b001110".U
    def amoxorW  = "b010010".U
    def amoandW  = "b010110".U
    def amoorW   = "b011010".U
    def amominW  = "b011110".U
    def amomaxW  = "b100010".U
    def amominuW = "b100110".U
    def amomaxuW = "b101010".U
    def amocasW  = "b101110".U

    def lrD      = "b000011".U
    def scD      = "b000111".U
    def amoswapD = "b001011".U
    def amoaddD  = "b001111".U
    def amoxorD  = "b010011".U
    def amoandD  = "b010111".U
    def amoorD   = "b011011".U
    def amominD  = "b011111".U
    def amomaxD  = "b100011".U
    def amominuD = "b100111".U
    def amomaxuD = "b101011".U
    def amocasD  = "b101111".U
    def amocasQ  = "b101100".U

    def size(op:  UInt): UInt = op(1, 0)
    def isLR(op:  UInt): Bool = op === lrW || op === lrD
    def isSC(op:  UInt): Bool = op === scW || op === scD
    def isCBO(op: UInt): Bool = op(3, 2) === "b11".U

    def apply(): UInt = UInt(FUOpType.Width.W)
  }

  /* Bit manipulation: Zba/Zbb/Zbs (the RVB23 B set) and Zicond. */
  object BKUOpType {
    // Zba and shifts use the same operation-family layout as ALUOpType.
    def slliUw   = "b000_0000".U
    def rol      = "b000_1001".U
    def ror      = "b000_1011".U
    def rolw     = "b001_1100".U
    def rorw     = "b001_1101".U
    def addUw    = "b010_0000".U
    def sh1addUw = "b010_1000".U
    def sh1add   = "b010_1001".U
    def sh2addUw = "b010_1010".U
    def sh2add   = "b010_1011".U
    def sh3addUw = "b010_1100".U
    def sh3add   = "b010_1101".U

    def maxu = "b011_0100".U
    def minu = "b011_0101".U
    def max  = "b011_0110".U
    def min  = "b011_0111".U

    def andn  = "b100_0001".U
    def orn   = "b100_0011".U
    def xnor  = "b100_0101".U
    def orcb  = "b100_0110".U
    def rev8  = "b100_0111".U
    def sextb = "b100_1000".U
    def sexth = "b100_1010".U
    def zexth = "b110_0001".U

    def bclr = "b000_0010".U
    def bset = "b000_0011".U
    def binv = "b000_0100".U
    def bext = "b000_0110".U

    // Register/immediate forms share the operation; SrcType selects the index.
    def rori  = ror
    def roriw = rorw
    def bclri = bclr
    def bexti = bext
    def binvi = binv
    def bseti = bset

    def czeroEqz = "b111_0100".U
    def czeroNez = "b111_0110".U

    // Count operations use a tagged subspace so they cannot alias rotate codes.
    def clz   = "b10_001000".U
    def clzw  = "b10_001001".U
    def ctz   = "b10_001010".U
    def ctzw  = "b10_001011".U
    def cpop  = "b10_001100".U
    def cpopw = "b10_001101".U

    def apply(): UInt = UInt(FUOpType.Width.W)
  }

  /* Floating-point add/compare/sign-injection and Zfa arithmetic. */
  object FALUOpType {
    // [6:5] format: H=00, S=01, D=10; [4:0] operation.
    def faddS   = "b01_00000".U
    def fsubS   = "b01_00001".U
    def fminS   = "b01_00010".U
    def fmaxS   = "b01_00011".U
    def fsgnjS  = "b01_00110".U
    def fsgnjnS = "b01_00111".U
    def fsgnjxS = "b01_01000".U
    def feqS    = "b01_01001".U
    def fltS    = "b01_01011".U
    def fleS    = "b01_01100".U
    def fleqS   = "b01_01101".U
    def fltqS   = "b01_01110".U
    def fclassS = "b01_01111".U
    def fliS    = "b01_10000".U
    def fmaxmS  = "b01_10011".U
    def fminmS  = "b01_11110".U

    def faddD   = "b10_00000".U
    def fsubD   = "b10_00001".U
    def fminD   = "b10_00010".U
    def fmaxD   = "b10_00011".U
    def fsgnjD  = "b10_00110".U
    def fsgnjnD = "b10_00111".U
    def fsgnjxD = "b10_01000".U
    def feqD    = "b10_01001".U
    def fltD    = "b10_01011".U
    def fleD    = "b10_01100".U
    def fleqD   = "b10_01101".U
    def fltqD   = "b10_01110".U
    def fclassD = "b10_01111".U
    def fliD    = "b10_10000".U
    def fmaxmD  = "b10_10011".U
    def fminmD  = "b10_11110".U

    def fliH = "b00_10000".U

    def format(op: UInt): UInt = op(6, 5)
    def opcode(op: UInt): UInt = op(4, 0)

    def apply(): UInt = UInt(FUOpType.Width.W)
  }

  /* Floating-point fused multiply-add and multiply operations. */
  object FMACOpType {
    // [5:4] format: S=01, D=10; [3:0] operation.
    def fmulS   = "b01_0000".U
    def fmaddS  = "b01_0001".U
    def fmsubS  = "b01_0010".U
    def fnmsubS = "b01_0011".U
    def fnmaddS = "b01_0100".U

    def fmulD   = "b10_0000".U
    def fmaddD  = "b10_0001".U
    def fmsubD  = "b10_0010".U
    def fnmsubD = "b10_0011".U
    def fnmaddD = "b10_0100".U

    def format(op: UInt): UInt = op(5, 4)
    def opcode(op: UInt): UInt = op(3, 0)

    def apply(): UInt = UInt(FUOpType.Width.W)
  }

  /* Floating-point conversions and register moves. Direction, integer signedness and source/destination formats
   * are encoded here so execution need not recover them from the instruction.
   */
  object FCVTOpType {
    // [8:7] kind: 00 move, 01 fp->int, 10 int->fp, 11 fp->fp/Zfa.
    // Floating formats: H=00, S=01, D=10. Integer width: W=0, L=1.

    // move: kind ## fp-to-int ## format ## padding
    def fmvHX = "b00_0_00_0000".U
    def fmvXH = "b00_1_00_0000".U
    def fmvWX = "b00_0_01_0000".U
    def fmvXW = "b00_1_01_0000".U
    def fmvDX = "b00_0_10_0000".U
    def fmvXD = "b00_1_10_0000".U

    // fp->int: kind ## is-long ## unsigned ## source-format ## padding
    def fcvtWS  = "b01_0_0_01_000".U
    def fcvtWuS = "b01_0_1_01_000".U
    def fcvtLS  = "b01_1_0_01_000".U
    def fcvtLuS = "b01_1_1_01_000".U
    def fcvtWD  = "b01_0_0_10_000".U
    def fcvtWuD = "b01_0_1_10_000".U
    def fcvtLD  = "b01_1_0_10_000".U
    def fcvtLuD = "b01_1_1_10_000".U

    // int->fp: kind ## destination-format ## is-long ## unsigned ## padding
    def fcvtSW  = "b10_01_0_0_000".U
    def fcvtSWu = "b10_01_0_1_000".U
    def fcvtSL  = "b10_01_1_0_000".U
    def fcvtSLu = "b10_01_1_1_000".U
    def fcvtDW  = "b10_10_0_0_000".U
    def fcvtDWu = "b10_10_0_1_000".U
    def fcvtDL  = "b10_10_1_0_000".U
    def fcvtDLu = "b10_10_1_1_000".U

    // fp->fp: kind ## 00 ## source-format ## destination-format ## padding
    def fcvtSD = "b11_00_10_01_0".U
    def fcvtDS = "b11_00_01_10_0".U
    def fcvtSH = "b11_00_00_01_0".U
    def fcvtHS = "b11_00_01_00_0".U

    // Zfa: kind ## subkind ## source-format ## nx ## padding
    def froundS   = "b11_01_01_0_00".U
    def froundnxS = "b11_01_01_1_00".U
    def froundD   = "b11_01_10_0_00".U
    def froundnxD = "b11_01_10_1_00".U
    def fcvtmodWD = "b11_10_10_001".U

    def kind(op:      UInt): UInt = op(8, 7)
    def isMove(op:    UInt): Bool = kind(op) === "b00".U
    def isFPToInt(op: UInt): Bool = kind(op) === "b01".U
    def isIntToFP(op: UInt): Bool = kind(op) === "b10".U

    def apply(): UInt = UInt(FUOpType.Width.W)
  }

  /* Floating-point divide and square root. */
  object FDivSqrtOpType {
    // [2:1] format: S=01, D=10; [0] square root.
    def fdivS  = "b01_0".U
    def fsqrtS = "b01_1".U
    def fdivD  = "b10_0".U
    def fsqrtD = "b10_1".U

    def format(op: UInt): UInt = op(2, 1)
    def isSqrt(op: UInt): Bool = op(0)

    def apply(): UInt = UInt(FUOpType.Width.W)
  }

  object ImmType {
    val Width = 3
    val None  = 0
    val I     = 1
    val S     = 2
    val B     = 3
    val U     = 4
    val J     = 5
    val Z     = 6

    /** FLI encodes a five-bit floating-point constant index in the rs1 field. */
    val FLI = 7

    def apply(): UInt = UInt(Width.W)
  }

  /** Packed immediate payload. Decode retains instruction-encoded bits; execution extends to XLEN. B/J omit their
    * implicit zero LSB and U retains 20 bits without the 12-bit shift, keeping the payload at width bits.
    */
  object ImmPacking {
    val Width = 20

    /** Extract the immediate payload selected by `immType` from a 32-bit instruction. */
    def pack(instr: UInt, immType: UInt): UInt =
      MuxLookup(immType, 0.U(Width.W))(
        Seq(
          ImmType.I.U(ImmType.Width.W)   -> instr(31, 20),
          ImmType.S.U(ImmType.Width.W)   -> Cat(instr(31, 25), instr(11, 7)),
          ImmType.B.U(ImmType.Width.W)   -> Cat(instr(31), instr(7), instr(30, 25), instr(11, 8)),
          ImmType.U.U(ImmType.Width.W)   -> instr(31, 12),
          ImmType.J.U(ImmType.Width.W)   -> Cat(instr(31), instr(19, 12), instr(20), instr(30, 21)),
          ImmType.Z.U(ImmType.Width.W)   -> instr(31, 20),
          ImmType.FLI.U(ImmType.Width.W) -> instr(19, 15),
        )
      )

    /** Expand a packed immediate to XLEN using its encoding type. */
    def extend(packed: UInt, immType: UInt, xlen: Int): UInt = {
      require(xlen >= 32, "packed immediates are defined for XLEN >= 32")

      def signed(value: UInt, valueWidth: Int): UInt =
        if (valueWidth >= xlen) value
        else Cat(Fill(xlen - valueWidth, value(valueWidth - 1)), value)

      def unsigned(value: UInt, valueWidth: Int): UInt =
        if (valueWidth >= xlen) value
        else Cat(0.U((xlen - valueWidth).W), value)

      MuxLookup(immType, 0.U(xlen.W))(
        Seq(
          ImmType.I.U(ImmType.Width.W)   -> signed(packed(11, 0), 12),
          ImmType.S.U(ImmType.Width.W)   -> signed(packed(11, 0), 12),
          ImmType.B.U(ImmType.Width.W)   -> signed(Cat(packed(11, 0), 0.U(1.W)), 13),
          ImmType.U.U(ImmType.Width.W)   -> signed(Cat(packed(19, 0), 0.U(12.W)), 32),
          ImmType.J.U(ImmType.Width.W)   -> signed(Cat(packed(19, 0), 0.U(1.W)), 21),
          ImmType.Z.U(ImmType.Width.W)   -> unsigned(packed(11, 0), 12),
          ImmType.FLI.U(ImmType.Width.W) -> unsigned(packed(4, 0), 5),
        )
      )
    }
  }

  object CommitType {
    val Width     = 3
    val Normal    = 0
    val Exception = 1
    val Fence     = 2
    val Redirect  = 3
    val NoCommit  = 4
    val Load      = 5
    val Store     = 6
    val Atomic    = 7

    def apply(): UInt = UInt(Width.W)
  }

  object RedirectCause {
    val Width            = 2
    val BranchMispredict = 0
    val Exception        = 1
    val Replay           = 2
    val Other            = 3

    def apply(): UInt = UInt(Width.W)
  }

  /** Connect matching fields from a source-shaped bundle. Only fields present in both records are connected; callers
    * explicitly handle fields with different names.
    */
  def connectSamePort(bundleSource: Bundle, bundleSink: Bundle): Unit = {
    bundleSource.elements.foreach { case (name, data) =>
      if (bundleSink.elements.contains(name)) {
        data := bundleSink.elements(name)
      }
    }
  }

  /** Decode output before rename. Contains scalar RVB23 and out-of-order backend metadata, excluding vector,
    * virtualization, SSIT/WaitTable and debug single-step state.
    */
  class DecodedInst(val params: BundleParams = BundleParams()) extends Bundle {

    /** Raw instruction for exception reporting, debug and commit-time identification. */
    val instr = UInt(params.instructionWidth.W)

    /** Fetch fault on the second halfword; its address is recovered from the FTQ at retirement. */
    val fetchFaultSecondHalf = Bool()
    val lastIsRVC            = Bool()
    val retireCount          = UInt(2.W)
    val commitFTQOffset      = UInt(params.ftqOffsetWidth.W)

    /** Unified exception bitmap including frontend, fetch and illegal-instruction faults. */
    val exceptionBits = UInt(params.exceptionBits.W)

    /** FTQ entry pointer; with `ftqOffset` it identifies the instruction across the frontend pipeline. */
    val ftqPtr = new FTQPtr

    /** Last halfword of the instruction within its FTQ entry. */
    val ftqOffset = UInt(params.ftqOffsetWidth.W)

    /** Last instruction in this FTQ entry; fusion and ROB compression cannot cross this boundary. */
    val isLastInFTQEntry = Bool()

    /** Source kind per slot: integer register, floating-point register, immediate or none. */
    val srcType = Vec(params.numSrc, SrcType())

    /** Decoded logical source register indices, converted to psrc during rename. */
    val logicalSrc = Vec(params.numSrc, UInt(params.logicalRegWidth.W))

    /** Logical destination register index. */
    val logicalDest = UInt(params.logicalRegWidth.W)

    /** Functional-unit class; together with fuOpType uniquely identifies the scalar operation. */
    val fuType = FUType()

    /** Unit-local opcode interpreted according to fuType. */
    val fuOpType = FUOpType()

    /** Instruction writes the integer register file. */
    val intWen = Bool()

    /** Instruction writes the floating-point register file. */
    val fpWen = Bool()

    /** Wait for older instructions to advance, as required by selected CSR and memory-ordering instructions. */
    val waitForward = Bool()

    /** Prevent younger instructions from passing this instruction. */
    val blockBackward = Bool()

    /** Flush younger pipeline state when this instruction commits. */
    val commitSelfFlush = Bool()

    /** Instruction may share a ROB entry with adjacent simple instructions. */
    val canROBCompress = Bool()

    /** Immediate encoding kind used by fusion and execution operand selection. */
    val immType = ImmType()

    /** Packed immediate, extended to XLEN by ImmPacking.extend at execution. */
    val imm = UInt(ImmPacking.Width.W)

    /** Integer register move eligible for elimination at rename. */
    val isMove = Bool()

    /** Instruction class used by ROB and commit. */
    val commitType = CommitType()

    /** Whether an exception is present; keep exception state in one place to avoid divergence from the bitmap. */
    def hasException: Bool = exceptionBits.orR
  }

  /** Shared scalar fusion source-selection metadata. */
  class FusionInfo extends Bundle {
    val rs2FromRs1  = Bool()
    val rs2FromRs2  = Bool()
    val rs2FromZero = Bool()
  }

  /** Minimal identity kept for an instruction that raised a frontend trap. */
  class TrapInstInfo(val params: BundleParams = BundleParams()) extends Bundle {
    val instr     = UInt(params.instructionWidth.W)
    val ftqPtr    = new FTQPtr
    val ftqOffset = UInt(params.ftqOffsetWidth.W)

    /** Compare two instructions in FTQ order using wrap-aware pointer age. */
    def needFlush(currentFTQPtr: FTQPtr, currentFTQOffset: UInt): Bool =
      (ftqPtr === currentFTQPtr && ftqOffset > currentFTQOffset) ||
        (ftqPtr > currentFTQPtr)

    def sameInst(currentFTQPtr: FTQPtr, currentFTQOffset: UInt): Bool =
      (ftqPtr === currentFTQPtr) && (ftqOffset === currentFTQOffset)

    def fromDecodedInst(decodedInst: DecodedInst): Unit = {
      instr     := decodedInst.instr
      ftqPtr    := decodedInst.ftqPtr
      ftqOffset := decodedInst.ftqOffset
    }
  }

  /** Renamed instruction sent to dispatch. RVB23 constrains instruction, register and exception semantics; ROB, LSQ,
    * prediction, dependency and snapshot fields support precise exceptions and out-of-order execution.
    */
  class DynInst(val params: BundleParams = BundleParams()) extends Bundle {

    /** Raw instruction encoding. */
    val instr = UInt(params.instructionWidth.W)

    /** Fetch fault on the second halfword; its address is recovered from the FTQ at retirement. */
    val fetchFaultSecondHalf = Bool()
    val lastIsRVC            = Bool()
    val commitFTQOffset      = UInt(params.ftqOffsetWidth.W)

    /** Unified exception bitmap; a nonzero value prevents normal architectural writeback. */
    val exceptionBits = UInt(params.exceptionBits.W)

    /** FTQ entry pointer; with `ftqOffset` it identifies the instruction after rename. */
    val ftqPtr = new FTQPtr

    /** Slot within the FTQ entry. */
    val ftqOffset = UInt(params.ftqOffsetWidth.W)

    /** Source kinds retained after rename to select the register file and wakeup domain. */
    val srcType = Vec(params.numSrc, SrcType())

    /** Logical destination for mapping recovery at commit or redirect. */
    val logicalDest = UInt(params.logicalRegWidth.W)

    /** Functional-unit class. */
    val fuType = FUType()

    /** Unit-local opcode. */
    val fuOpType = FUOpType()

    /** Integer register write enable. */
    val intWen = Bool()

    /** Floating-point register write enable. */
    val fpWen = Bool()

    /** Wait for older instructions to advance. */
    val waitForward = Bool()

    /** Prevent younger instructions from passing. */
    val blockBackward = Bool()

    /** Flush younger pipeline state at commit. */
    val commitSelfFlush = Bool()

    /** Immediate encoding kind. */
    val immType = ImmType()

    /** Packed immediate, extended at execution. */
    val imm = UInt(ImmPacking.Width.W)

    /** Commit class. */
    val commitType = CommitType()

    /** Renamed physical source register indices. */
    val psrc = Vec(params.numSrc, UInt(params.physicalRegWidth.W))

    /** Newly allocated physical destination, or reused source for an eliminated move. */
    val pdest = UInt(params.physicalRegWidth.W)

    /** ROB entry containing this instruction. */
    val robIdx        = UInt(params.robIndexWidth.W)
    val robUopIdx     = UInt(params.uop.uopIndexWidth.W)
    val snapshotFirst = Bool()
    val snapshotSlot  = UInt(2.W)

    /** Immutable membership, completion and architectural retirement metadata for the entire ROB group. */
    val group = new ROBGroupInfo(params.uop)

    /** Move was eliminated by reusing its physical source register. */
    val eliminatedMove = Bool()

    /** Exception predicate derived combinationally from the bitmap, without duplicate stored state. */
    def hasException: Bool = exceptionBits.orR

    def isMemory: Bool = FUType.isMemory(fuType)

    def isLoad: Bool = FUType.isLoad(fuType)

    def isStore: Bool = FUType.isStore(fuType)

    def isControlFlow: Bool = FUType.isControlFlow(fuType)

    def needWriteRF: Bool = intWen || fpWen
  }

  /** Marker for a writeback source used by scheduler bookkeeping. */
  trait BundleSource {
    var wakeupSource = "undefined"
    var sourceIndex  = 0
  }

  /** Per-stage response encoding, matching XiangShan RespType. block means the stage failed and the entry must clear
    * issued and retry. uncertain means the stage passed but completion still awaits downstream feedback; retain the
    * entry without reissuing. success allows entry removal. Memory requests return uncertain after DataPath acceptance
    * and wait for terminal LSU feedback.
    */
  object IssueRespType {
    val Width     = 2
    val Block     = 0
    val Uncertain = 1
    val Success   = 3

    def isBlocked(resp:   UInt): Bool = resp === Block.U
    def isUncertain(resp: UInt): Bool = resp === Uncertain.U
    def isSuccess(resp:   UInt): Bool = resp === Success.U
  }

  /** Issue-queue entry response. block requests a retry, success releases the entry, and uncertain waits for final
    * completion such as LSU feedback. fuType identifies the busy-table latency slot to release.
    */
  class IssueEntryResponse(val params: BundleParams = BundleParams()) extends Bundle {
    val fuType = FUType()
    val resp   = UInt(IssueRespType.Width.W)
  }

  final case class IssueTransportShape(
    raw:    Boolean = true,
    alu:    Boolean = true,
    branch: Boolean = true,
    fp:     Boolean = true,
    atomic: Boolean = true,
    mem:    Boolean = true,
  )

  /** Metadata captured before operand reads; no operand values or PC results exist yet. */
  class IssueControl(val params: BundleParams, val exuParams: ExecutionUnitParams, val shape: IssueTransportShape)
      extends Bundle {
    val fuType          = FUType()
    val fuOpType        = FUOpType()
    val raw             = Option.when(shape.raw)(UInt(params.instructionWidth.W))
    val usesPC          = Option.when(shape.alu)(Bool())
    val rm              = Option.when(shape.fp)(UInt(3.W))
    val aqrl            = Option.when(shape.atomic)(UInt(2.W))
    def instr: UInt     = raw.getOrElse(
      Mux(usesPC.getOrElse(false.B), "h17".U(32.W), 0.U(32.W)) |
        (rm.getOrElse(0.U(3.W)) << 12) | (aqrl.getOrElse(0.U(2.W)) << 25)
    )
    val imm             = UInt(ImmPacking.Width.W)
    val isRVCField      = Option.when(shape.branch)(Bool())
    def isRVC: Bool     = isRVCField.getOrElse(false.B)
    val robIdx          = UInt(params.robIndexWidth.W)
    val robUopIdx       = UInt(params.uop.uopIndexWidth.W)
    val pdest           = UInt(params.physicalRegWidth.W)
    val intWen          = Bool()
    val fpWen           = Bool()
    val commitSelfFlush = Bool()
    val anchor          = Option.when(shape.alu || shape.branch)(new ansercore.backend.datapath.PCAnchor(params))
    def ftqPtr: FTQPtr  = anchor.map(_.ftqPtr).getOrElse(0.U.asTypeOf(new FTQPtr))
    def ftqOffset: UInt = anchor.map(_.ftqOffset).getOrElse(0.U(params.ftqOffsetWidth.W))
    val lqIndex         = Option.when(shape.mem)(UInt(params.queueIndexWidth.W))
    val sqIndex         = Option.when(shape.mem)(UInt(params.queueIndexWidth.W))
    def lqIdx: UInt     = lqIndex.getOrElse(0.U(params.queueIndexWidth.W))
    def sqIdx: UInt     = sqIndex.getOrElse(0.U(params.queueIndexWidth.W))
    val dataSources     = Vec(exuParams.numRegSrc, DataSource())
    val exuSources      = Vec(exuParams.numRegSrc, UInt(widthFor(params.maxEXUCount + 1).W))
    val loadDependency  = Vec(params.loadPipelineWidth, UInt(params.loadDependencyWidth.W))
  }

  /** Issue-queue-to-datapath interface. */
  class IssueQueueIssueBundle(
    val issueParams: IssueQueueParams    = IssueQueueParams(),
    val exuParams:   ExecutionUnitParams = ExecutionUnitParams(),
    val params:      BundleParams        = BundleParams(),
    val shape:       IssueTransportShape = IssueTransportShape(),
  ) extends Bundle {
    // `srcType` is separate from `src`; it selects the source of each value.
    // Keep srcType separate from src; the type determines each value's source.
    val srcType     = Vec(exuParams.numRegSrc, SrcType())
    val regCacheIdx = Option.when(params.enableRegCache)(
      Vec(exuParams.numRegSrc, UInt(params.regCacheIndexWidth.W))
    )
    val immType     = ImmType()

    /** Physical source addresses used by DataPath for the PRF read ports. */
    val psrc   = Vec(exuParams.numRegSrc, UInt(params.physicalRegWidth.W))
    val common = new IssueControl(params, exuParams, shape)

    /** Combinational view after metadata capture; DataPath supplies the real operand/PC values. */
    def full: EXUInput = {
      val out = WireInit(0.U.asTypeOf(new EXUInput(params, exuParams)))
      out.fromIssueBundle(this)
      out
    }

    def exuIdx: Int = exuParams.exuIdx

    def wakeupSourceEXUIdx: Seq[Int] = issueParams.wakeupSourceEXUIdx
  }

  /** Per-EXU fixed-latency writeback reservations, merged by physical write port in the central busy table. */
  class WBFUBusyTableWriteBundle(
    val tableWidth: Int
  ) extends Bundle {

    /** Slot reservations indexed by remaining fixed latency. */
    val intWBBusyTable = UInt(tableWidth.W)
    val fpWBBusyTable  = UInt(tableWidth.W)
  }

  /** Busy-table read payload. */
  class WBFUBusyTableReadBundle(
    val tableWidth: Int
  ) extends Bundle {
    val intWBBusyTable = UInt(tableWidth.W)
    val fpWBBusyTable  = UInt(tableWidth.W)
  }

  class ImmInfo(val params: BundleParams = BundleParams()) extends Bundle {
    val imm     = UInt(ImmPacking.Width.W)
    val immType = ImmType()
  }

  /** Architectural addresses remain XLEN wide; this encoding is only for aligned PC storage. */
  final case class AddressParams(xlen: Int = 64, addressBits: Int = 48) {
    require(xlen == 64 && addressBits >= 39 && addressBits < xlen)
  }

  class CompactPC(val config: AddressParams = AddressParams()) extends Bundle {
    val low          = UInt((config.addressBits - 1).W)
    val upperOnes    = Bool()
    def expand: UInt = Cat(Fill(config.xlen - config.addressBits, upperOnes), low, 0.U(1.W))
  }

  /** Control-flow redirect emitted by an execution unit. */
  class Redirect(val params: BundleParams = BundleParams()) extends Bundle {
    val target            = UInt(params.pcWidth.W)
    val taken             = Bool()
    val targetAccessFault = Bool()
    val targetPageFault   = Bool()
    val cause             = RedirectCause()
    val robIdx            = UInt(params.robIndexWidth.W)
  }

  /** Combinational compatibility view for operand selection and bring-up execution models. Never register this type:
    * pre-read metadata uses IssueQueueIssueBundle and held execution operands use the consumer-specific ExecRequest.
    */
  class EXUInput(
    val params:    BundleParams        = BundleParams(),
    val exuParams: ExecutionUnitParams = ExecutionUnitParams(),
    copyWakeupOut: Boolean             = false,
    copyNum:       Int                 = 0,
  ) extends Bundle {
    require(copyNum >= 0, "copyNum must be non-negative")
    require(copyNum <= params.maxWakeupCopies, "copyNum exceeds configured wakeup capacity")

    val fuType   = FUType()
    val fuOpType = FUOpType()
    val immType  = ImmType()
    val srcType  = Vec(exuParams.numRegSrc, SrcType())
    val src      = Vec(exuParams.numRegSrc, UInt(exuParams.srcDataWidth.W))

    /** Packed immediate; expand with `ImmPacking.extend` before use. */
    val instr        = UInt(params.instructionWidth.W)
    val imm          = UInt(ImmPacking.Width.W)
    val nextPCOffset = UInt(params.pcWidth.W)
    val robIdx       = UInt(params.robIndexWidth.W)
    val robUopIdx    = UInt(params.uop.uopIndexWidth.W)
    val iqIdx        = UInt(params.queueIndexWidth.W)
    val isFirstIssue = Bool()

    // Copy fields are meaningful only when copyValid is asserted.
    // Replicated fields are meaningful only when copyValid is set.
    val copyValid  = Bool()
    val copyDest   = Vec(math.max(copyNum, 1), UInt(params.physicalRegWidth.W))
    val copyIntWen = Vec(math.max(copyNum, 1), Bool())
    val copyFPWen  = Vec(math.max(copyNum, 1), Bool())

    val pdest             = UInt(params.physicalRegWidth.W)
    val intWen            = Bool()
    val fpWen             = Bool()
    val needsRoundingMode = Bool()
    val commitSelfFlush   = Bool()
    val pc                = UInt(params.pcWidth.W)
    val ftqPtr            = new FTQPtr
    val ftqOffset         = UInt(params.ftqOffsetWidth.W)

    val predictTarget = UInt(params.pcWidth.W)
    val predictTaken  = Bool()
    val predictValid  = Bool()

    // LSQ indices remain part of the scalar memory pipeline. SSIT/WaitTable
    // prediction fields are intentionally absent until that predictor exists.
    val lqIdx = UInt(params.queueIndexWidth.W)
    val sqIdx = UInt(params.queueIndexWidth.W)

    val dataSources    = Vec(exuParams.numRegSrc, DataSource())
    val exuSources     = Vec(
      exuParams.numRegSrc,
      UInt(widthFor(params.maxEXUCount + 1).W),
    )
    val srcTimer       = Vec(exuParams.numRegSrc, UInt(3.W))
    val loadDependency = Vec(
      params.loadPipelineWidth,
      UInt(params.loadDependencyWidth.W),
    )

    def fromIssueBundle(source: IssueQueueIssueBundle): Unit = {
      connectSamePort(this, source.common)
      srcType      := source.srcType
      immType      := source.immType
      nextPCOffset := Mux(source.common.isRVC, 2.U, 4.U)
      instr        := source.common.instr
      ftqPtr       := source.common.ftqPtr
      ftqOffset    := source.common.ftqOffset
      lqIdx        := source.common.lqIdx
      sqIdx        := source.common.sqIdx
    }

  }

  /** Execution-unit result. */
  class EXUOutput(
    val params:    BundleParams        = BundleParams(),
    val exuParams: ExecutionUnitParams = ExecutionUnitParams(),
  ) extends Bundle
      with BundleSource {
    val data            = Vec(
      exuParams.wbPathNum,
      UInt(exuParams.destDataWidth.W),
    )
    val pdest           = UInt(params.physicalRegWidth.W)
    val robIdx          = UInt(params.robIndexWidth.W)
    val robUopIdx       = UInt(params.uop.uopIndexWidth.W)
    val fuType          = FUType()
    val intWen          = Bool()
    val fpWen           = Bool()
    val redirect        = Valid(new Redirect(params))
    val fpFlags         = UInt(5.W)
    val writeFPFlags    = Bool()
    val exceptionBits   = UInt(params.exceptionBits.W)
    val hasException    = Bool()
    val commitSelfFlush = Bool()
    val replayInst      = Bool()
    val lqIdx           = UInt(params.queueIndexWidth.W)
    val sqIdx           = UInt(params.queueIndexWidth.W)
    val ftqPtr          = new FTQPtr
    val ftqOffset       = UInt(params.ftqOffsetWidth.W)
    val trapValue       = UInt(params.xlen.W)
    val resolvedNextPC  = Valid(UInt(params.pcWidth.W))
  }

  /** Register-file write port. */
  class RegisterWriteBundle(
    val addressWidth: Int,
    val dataWidth:    Int,
  ) extends Bundle {
    require(addressWidth > 0 && dataWidth > 0, "register-write widths must be positive")

    val wen  = Bool()
    val addr = UInt(addressWidth.W)
    val data = UInt(dataWidth.W)
  }

  /** Writeback payload from one selected result. dataIndex selects the result path at elaboration time as part of
    * physical write-port configuration; it is not a hardware mux select.
    */
  class WriteBackBundle(
    val params:    BundleParams        = BundleParams(),
    val exuParams: ExecutionUnitParams = ExecutionUnitParams(),
    val dataIndex: Int                 = 0,
  ) extends Bundle
      with BundleSource {
    require(dataIndex >= 0 && dataIndex < exuParams.wbPathNum, "invalid writeback data index")

    val intWen          = Bool()
    val fpWen           = Bool()
    val pdest           = UInt(params.physicalRegWidth.W)
    val data            = UInt(exuParams.destDataWidth.W)
    val robIdx          = UInt(params.robIndexWidth.W)
    val commitSelfFlush = Bool()
    val replayInst      = Bool()
    val redirect        = Valid(new Redirect(params))
    val fpFlags         = UInt(5.W)
    val writeFPFlags    = Bool()
    val exceptionBits   = UInt(params.exceptionBits.W)
    val hasException    = Bool()
    val ftqPtr          = new FTQPtr

    def fromEXUOutput(source: EXUOutput): Unit = {
      intWen          := source.intWen
      fpWen           := source.fpWen
      pdest           := source.pdest
      data            := source.data(dataIndex)
      robIdx          := source.robIdx
      commitSelfFlush := source.commitSelfFlush
      replayInst      := source.replayInst
      redirect        := source.redirect
      fpFlags         := source.fpFlags
      writeFPFlags    := source.writeFPFlags
      exceptionBits   := source.exceptionBits
      hasException    := source.hasException
      ftqPtr          := source.ftqPtr
    }

    def asIntRFWriteBundle(fire: Bool): RegisterWriteBundle = {
      val write = Wire(new RegisterWriteBundle(params.physicalRegWidth, exuParams.destDataWidth))
      write.wen  := intWen && fire
      write.addr := pdest
      write.data := data
      write
    }

    def asFPRFWriteBundle(fire: Bool): RegisterWriteBundle = {
      val write = Wire(new RegisterWriteBundle(params.physicalRegWidth, exuParams.destDataWidth))
      write.wen  := fpWen && fire
      write.addr := pdest
      write.data := data
      write
    }
  }

  /** Bypass result from an execution unit to a datapath input. */
  class EXUBypassBundle(
    val params:    BundleParams        = BundleParams(),
    val exuParams: ExecutionUnitParams = ExecutionUnitParams(),
  ) extends Bundle {
    val intWen = Bool()
    val data   = UInt(exuParams.destDataWidth.W)
    val pdest  = UInt(params.physicalRegWidth.W)
  }

  /** Internal exception bitmap, deliberately distinct from the RISC-V mcause encoding. */
  object ExceptionBits {
    val IllegalInstruction = 0
    val FetchMisaligned    = 1
    val FetchAccessFault   = 2
    val FetchPageFault     = 3
    val Breakpoint         = 4
    val LoadMisaligned     = 5
    val LoadAccessFault    = 6
    val LoadPageFault      = 7
    val StoreMisaligned    = 8
    val StoreAccessFault   = 9
    val StorePageFault     = 10
    val EcallU             = 11
    val EcallS             = 12
    val EcallM             = 13
  }

  /** Commit-time exception information. */
  class ExceptionInfo(val params: BundleParams = BundleParams()) extends Bundle {
    val pc            = UInt(params.pcWidth.W)
    val instr         = UInt(params.instructionWidth.W)
    val commitType    = CommitType()
    val exceptionBits = UInt(params.exceptionBits.W)
    val isBreakpoint  = Bool()
    val isFetchFault  = Bool()
    val causeAddress  = UInt(params.xlen.W)
    val singleStep    = Bool()
    val isInterrupt   = Bool()
    val isMemory      = Bool()
    val wasRedirected = Bool()
  }

  object FULatency {
    def apply(params: BundleParams = BundleParams()): UInt =
      UInt(widthFor(params.maxLatency + 1).W)

    def width(params: BundleParams = BundleParams()): Int =
      widthFor(params.maxLatency + 1)
  }

  /** Encoded source execution-unit selector. */
  class EXUSource(val sourceCount: Int) extends Bundle {
    require(sourceCount > 0, "sourceCount must be positive")

    val value = UInt(widthFor(sourceCount + 1).W)

    /** Convert the local encoded source index to one-hot form. */
    def toEXUOH: Vec[Bool] = {
      val result = Wire(Vec(sourceCount, Bool()))
      for (index <- 0 until sourceCount) {
        result(index) := value === index.U
      }
      result
    }

    /** Expand only the ordered execution-unit subset accepted by a consumer. */
    def toEXUOH(filter: Seq[Int]): Vec[Bool] = {
      require(filter.nonEmpty, "filter must contain at least one source")
      require(
        filter.forall(index => index >= 0 && index < sourceCount),
        "filter contains an invalid source index",
      )
      val result = Wire(Vec(filter.size, Bool()))
      for ((_, localIndex) <- filter.zipWithIndex) {
        result(localIndex) := value === localIndex.U
      }
      result
    }

    def fromEXUOH(exuOH: UInt): UInt =
      OHToUInt(exuOH)
  }

  object EXUSource {
    def apply(sourceCount: Int): EXUSource = new EXUSource(sourceCount)
  }

  /** Cancel a pending register wakeup. */
  class CancelSignal(val params: BundleParams = BundleParams()) extends Bundle {
    val intWen = Bool()
    val fpWen  = Bool()
    val pdest  = UInt(params.physicalRegWidth.W)
  }

  /** Independent cancellation signals per load pipeline. first/second match dependency bits 0/1 and denote cancellation
    * age, not failure cause or total load/cache latency. In the reference XiangShan LoadUnit/HybridUnit, ld1Cancel is
    * tied low and ld2Cancel carries cancellation. Retain both dependency ages even when only second is used: 01 -> 10
    * -> 00 aligns the cancellation window for one load.
    */
  class LoadCancel extends Bundle {
    val first  = Bool()
    val second = Bool()
  }

  object LoadShouldCancel {

    /** Match first against dependency bit 0 and second against bit 1 in every load pipeline, then OR the matches.
      * Cancellation follows dependency age, not the consumer's data0/data1 stage. It cancels the dependent source or
      * execution attempt, including non-load consumers such as ALUs.
      */
    def apply(loadDependency: Seq[UInt], ldCancel: Seq[LoadCancel]): Bool = {
      require(loadDependency.size == ldCancel.size, "dependency and cancel dimensions differ")
      val cancelSignals = loadDependency.zip(ldCancel).map { case (dependency, cancel) =>
        (cancel.first && dependency(0)) || (cancel.second && dependency(1))
      }
      cancelSignals.fold(false.B)(_ || _)
    }
  }
}
