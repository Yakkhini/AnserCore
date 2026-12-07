/* Physical-register free lists following Kunminghu's base/integer/standard split. Subclasses provide freeListInit,
 * tailPtrInit and archAllocates (which skips eliminated moves). Both forms use previous registered tail plus
 * current reclaimed count. Vector v0/vl, debug_rat and difftest interfaces are excluded.
 */
package ansercore.backend.rename

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles.BundleParams
import AnsRenameParams._
import ansercore.utils.{BitUtils, CircularQueuePtr, CircularQueuePtrHelper}

/** Position in a free-list ring; its capacity need not be a power of two. */
class AnsFreeListPtr(size: Int) extends CircularQueuePtr[AnsFreeListPtr](size) {
  override protected def newPtr: AnsFreeListPtr = new AnsFreeListPtr(entries)
}

object AnsFreeListPtr {
  def apply(size: Int, flag: Boolean, value: Int): AnsFreeListPtr = {
    require(value >= 0 && value < size, "free-list initial index is outside the ring")
    val ptr = Wire(new AnsFreeListPtr(size))
    ptr.flag  := flag.B
    ptr.value := value.U
    ptr
  }
}

class AnsFreeListIO(val params: BundleParams, val size: Int) extends Bundle {
  val redirect = Input(Bool())
  val walk     = Input(Bool())

  val allocateReq    = Input(Vec(params.renameWidth, Bool()))
  val walkReq        = Input(Vec(rabCommitWidth, Bool()))
  val allocatePhyReg = Output(Vec(params.renameWidth, UInt(params.physicalRegWidth.W)))
  val canAllocate    = Output(Bool())
  val doAllocate     = Input(Bool())

  val freeReq    = Input(Vec(rabCommitWidth, Bool()))
  val freePhyReg = Input(Vec(rabCommitWidth, UInt(params.physicalRegWidth.W)))

  val commit = Input(new AnsRabCommitIO(params))
  val snpt   = Input(new AnsSnapshotPort(params))

  val debugFreeCount   = Output(UInt(log2Ceil(size + 1).W))
  val snapshotFull     = Output(Bool())
  val snapshotValids   = Output(Vec(renameSnapshotNum, Bool()))
  val snapshotEnqIndex = Output(UInt(snapshotSelectWidth.W))
}

abstract class AnsBaseFreeList(val size: Int, val physicalRegs: Int, params: BundleParams) extends Module {
  val width = params.renameWidth

  val io = IO(new AnsFreeListIO(params, size))

  protected def freeListInit:                          Seq[UInt]
  protected def tailPtrInit:                           (Boolean, Int)
  protected def archAllocates(info: AnsRabCommitInfo): Bool

  val freeList = RegInit(VecInit(freeListInit))

  val headPtr     = RegInit(AnsFreeListPtr(size, false, 0))
  val headPtrOH   = RegInit(1.U(size.W))
  val archHeadPtr = RegInit(AnsFreeListPtr(size, false, 0))

  // One-hot positions zero through width steps ahead of headPtr provide width allocation candidates.
  val headPtrOHVec = VecInit((0 to width).map(step => BitUtils.rotateLeftOH(headPtrOH, step, size)))

  val snapshotGen = Module(new AnsSnapshotGenerator(headPtr))
  snapshotGen.io.enq      := io.snpt.snptEnq
  snapshotGen.io.enqData  := headPtr
  snapshotGen.io.deq      := io.snpt.snptDeq
  snapshotGen.io.redirect := io.redirect
  snapshotGen.io.flushVec := io.snpt.flushVec
  val snapshots = snapshotGen.io.snapshots

  io.snapshotFull     := snapshotGen.io.full
  io.snapshotValids   := snapshotGen.io.valids
  io.snapshotEnqIndex := snapshotGen.io.enqIndex

  // Redirect/snapshot recovery reaches headPtr after two cycles, matching Kunminghu.
  val lastCycleRedirect = RegNext(RegNext(io.redirect, false.B), false.B)
  val lastCycleSnpt     = RegNext(RegNext(io.snpt, 0.U.asTypeOf(io.snpt)))

  val walkCount           = PopCount(io.walkReq)
  val redirectedHeadPtr   = Mux(
    lastCycleSnpt.useSnpt,
    snapshots(lastCycleSnpt.snptSelect) + walkCount,
    archHeadPtr + walkCount,
  )
  val redirectedHeadPtrOH = Mux(
    lastCycleSnpt.useSnpt,
    (snapshots(lastCycleSnpt.snptSelect) + walkCount).toOH,
    (archHeadPtr + walkCount).toOH,
  )

  // Allocate candidates according to the number of preceding allocations.
  val indexWidth       = log2Ceil(width + 1)
  val phyRegCandidates = VecInit(headPtrOHVec.map(sel => Mux1H(sel, freeList)))
  for (i <- 0 until width) {
    val allocateIndex = Wire(UInt(indexWidth.W))
    allocateIndex        := PopCount(io.allocateReq.take(i))
    io.allocatePhyReg(i) := phyRegCandidates(allocateIndex)
  }

  // Advance the architectural head as required at commit.
  val archAlloc = (0 until rabCommitWidth).map(i => io.commit.commitValid(i) && archAllocates(io.commit.info(i)))
  archHeadPtr := Mux(io.commit.isCommit, archHeadPtr + PopCount(archAlloc), archHeadPtr)

  // Advance the speculative head for normal allocation or walk recovery.
  val walkAlloc   = io.walk && io.doAllocate
  val normalAlloc = io.canAllocate && io.doAllocate
  val doAllocate  = walkAlloc || normalAlloc
  val numAllocate = Wire(UInt(indexWidth.W))
  numAllocate := Mux(io.walk, PopCount(io.walkReq), PopCount(io.allocateReq))
  val headPtrAllocate   = Mux(lastCycleRedirect, redirectedHeadPtr, headPtr + numAllocate)
  val headPtrOHAllocate = Mux(lastCycleRedirect, redirectedHeadPtrOH, headPtrOHVec(numAllocate))
  val realDoAllocate    = lastCycleRedirect || (!io.redirect && doAllocate)
  headPtr   := Mux(realDoAllocate, headPtrAllocate, headPtr)
  headPtrOH := Mux(realDoAllocate, headPtrOHAllocate, headPtrOH)

  // Reclaim physical registers into the free list and advance the tail.
  val lastTailPtr = RegInit(AnsFreeListPtr(size, tailPtrInit._1, tailPtrInit._2))
  val tailPtr     = Wire(new AnsFreeListPtr(size))
  tailPtr           := lastTailPtr + PopCount(io.freeReq)
  for (i <- 0 until rabCommitWidth) {
    val offset = if (i == 0) 0.U else PopCount(io.freeReq.take(i))
    when(io.freeReq(i)) {
      freeList((lastTailPtr + offset).value) := io.freePhyReg(i)
    }
  }
  lastTailPtr       := tailPtr
  io.debugFreeCount := CircularQueuePtrHelper.distanceBetween(tailPtr, headPtr)

  // Register the free count before using it for allocation permission to shorten the path.
  val freeRegCnt = Mux(
    walkAlloc && !lastCycleRedirect,
    CircularQueuePtrHelper.distanceBetween(tailPtr, headPtr) - PopCount(io.walkReq),
    Mux(
      normalAlloc,
      CircularQueuePtrHelper.distanceBetween(tailPtr, headPtr) - PopCount(io.allocateReq),
      CircularQueuePtrHelper.distanceBetween(tailPtr, headPtr),
    ),
  )
  io.canAllocate := RegNext(freeRegCnt >= width.U, false.B)

  for (i <- 0 until rabCommitWidth) {
    when(io.freeReq(i)) {
      assert(io.freePhyReg(i) < physicalRegs.U, "free-list return is outside the physical register file")
      if (physicalRegs == AnsRenameParams.intPhyRegs) {
        assert(io.freePhyReg(i) =/= 0.U, "integer p0 must never enter the free list")
      }
    }
    for (j <- 0 until i) {
      when(io.freeReq(i) && io.freeReq(j)) {
        assert(io.freePhyReg(i) =/= io.freePhyReg(j), "a physical register was returned twice")
      }
    }
  }
  assert(CircularQueuePtrHelper.distanceBetween(tailPtr, headPtr) <= size.U, "free-list occupancy escaped its range")
  when(lastCycleRedirect && lastCycleSnpt.useSnpt) {
    assert(snapshotGen.io.valids(lastCycleSnpt.snptSelect), "free list selected an invalid snapshot")
  }
}

/** Integer free list with move elimination. */
class AnsMEFreeList(val params: BundleParams = BundleParams())
    extends AnsBaseFreeList(AnsRenameParams.intFreeListSize, AnsRenameParams.intPhyRegs, params) {

  // Initial entries are {1, 2, ..., size-1, 0}; physical zero is permanently mapped to x0 and never allocated.
  override protected def freeListInit: Seq[UInt] =
    (0 until size).map(i => ((i + 1) % size).U(params.physicalRegWidth.W))

  // The tail points at the final slot, giving an initial freeRegCnt of size - 1.
  override protected def tailPtrInit: (Boolean, Int) = (false, size - 1)

  // Eliminated moves allocate no physical register and do not advance the architectural head.
  override protected def archAllocates(info: AnsRabCommitInfo): Bool = info.rfWen && !info.isMove
}

/** Standard floating-point free list without move elimination. */
class AnsStdFreeList(val params: BundleParams = BundleParams())
    extends AnsBaseFreeList(AnsRenameParams.fpFreeListSize, AnsRenameParams.fpPhyRegs, params) {

  // Free entries start at fpLogicRegs; architectural RAT initially maps logical registers 0-31 to themselves.
  override protected def freeListInit: Seq[UInt] =
    (0 until size).map(i => (i + AnsRenameParams.fpLogicRegs).U(params.physicalRegWidth.W))

  // Initial tail is (flag=true, value=0), giving size free entries across the entire ring.
  override protected def tailPtrInit: (Boolean, Int) = (true, 0)

  // Every FP writer allocates a new register, so its old physical register becomes reclaimable at commit.
  override protected def archAllocates(info: AnsRabCommitInfo): Bool = info.fpWen
}
