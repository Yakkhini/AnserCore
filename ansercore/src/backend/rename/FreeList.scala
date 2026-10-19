// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Physical-register free lists following Kunminghu's base/integer/standard split. Subclasses provide freeListInit,
 * tailPtrInit and archAllocates (which skips eliminated moves). Both forms use previous registered tail plus
 * current reclaimed count. Vector v0/vl, debug_rat and difftest interfaces are excluded.
 */
package ansercore.backend.rename

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles.BundleParams
import RenameParams._
import utils.{CircularQueuePtr, CircularQueuePtrHelper}

/** Position in a free-list ring; its capacity need not be a power of two. */
class FreeListPtr(size: Int) extends CircularQueuePtr[FreeListPtr](size) {
  require(entries > 1, "a circular pointer needs at least two entries")
}

object FreeListPtr {
  def apply(size: Int, flag: Boolean, value: Int): FreeListPtr = {
    require(value >= 0 && value < size, "free-list initial index is outside the ring")
    val ptr = Wire(new FreeListPtr(size))
    ptr.flag  := flag.B
    ptr.value := value.U
    ptr
  }
}

class FreeListIO(val params: BundleParams, val size: Int) extends Bundle {
  val redirect       = Input(Bool())
  val cancelRecovery = Input(Bool())
  val installed      = Output(Bool())
  val restoreDone    = Output(Bool())
  val replaySafeNext = Output(Bool())
  val replayIdle     = Output(Bool())
  val walk           = Input(Bool())

  val allocateReq    = Input(Vec(params.renameWidth, Bool()))
  val walkReq        = Input(Vec(rabCommitWidth, Bool()))
  val allocatePhyReg = Output(Vec(params.renameWidth, UInt(params.physicalRegWidth.W)))
  val canAllocate    = Output(Bool())
  val doAllocate     = Input(Bool())

  val freeReq    = Input(Vec(rabCommitWidth, Bool()))
  val freePhyReg = Input(Vec(rabCommitWidth, UInt(params.physicalRegWidth.W)))

  val commit = Input(new RabCommitIO(params))
  val snpt   = Input(new SnapshotPort(params))

  val debugFreeCount   = Output(UInt(log2Ceil(size + 1).W))
  val snapshotFull     = Output(Bool())
  val snapshotValids   = Output(Vec(renameSnapshotNum, Bool()))
  val snapshotEnqIndex = Output(UInt(snapshotSelectWidth.W))
}

abstract class BaseFreeList(val size: Int, val physicalRegs: Int, params: BundleParams) extends Module {
  val width = params.renameWidth

  val io = IO(new FreeListIO(params, size))

  protected def freeListInit:                       Seq[UInt]
  protected def tailPtrInit:                        (Boolean, Int)
  protected def archAllocates(info: RabCommitInfo): Bool

  val freeList = RegInit(VecInit(freeListInit))

  val headPtr     = RegInit(FreeListPtr(size, false, 0))
  val headPtrOH   = RegInit(1.U(size.W))
  val archHeadPtr = RegInit(FreeListPtr(size, false, 0))

  // One-hot positions zero through width steps ahead of headPtr provide width allocation candidates.
  val headPtrOHVec = VecInit((0 to width).map(step => headPtrOH.rotateLeft(step)))

  val snapshotGen = Module(new SnapshotGenerator(headPtr))
  snapshotGen.io.enq      := io.snpt.snptEnq
  snapshotGen.io.enqData  := headPtr
  snapshotGen.io.deq      := io.snpt.snptDeq
  snapshotGen.io.redirect := io.redirect
  snapshotGen.io.flushVec := io.snpt.flushVec
  val snapshots         = snapshotGen.io.snapshots
  // Preserve the selected payload while redirect recovery traverses its two registered stages; the directory may
  // invalidate or reuse the slot before the restored head pointer is consumed.
  val selectedSnapshot  = Mux(io.snpt.useSnpt, snapshots(io.snpt.snptSelect), 0.U.asTypeOf(headPtr))
  val lastCycleSnapshot = RegNext(
    RegNext(selectedSnapshot, 0.U.asTypeOf(headPtr)),
    0.U.asTypeOf(headPtr),
  )

  io.snapshotFull     := snapshotGen.io.full
  io.snapshotValids   := snapshotGen.io.valids
  io.snapshotEnqIndex := snapshotGen.io.enqIndex

  // Redirect/snapshot recovery reaches headPtr after two cycles, matching Kunminghu.
  val restorePending    = RegNext(io.redirect && !io.cancelRecovery, false.B)
  val lastCycleRedirect = RegNext(restorePending && !io.cancelRecovery, false.B) && !io.cancelRecovery
  io.installed   := RegNext(lastCycleRedirect, false.B)
  io.restoreDone := io.installed && !io.cancelRecovery
  val lastCycleSnpt = RegNext(RegNext(io.snpt, 0.U.asTypeOf(io.snpt)))

  // Compute the two rotations independently of the final walk grant.
  private def countOH(bits: Vec[Bool]): UInt                = {
    val atLeast = true.B +: (1 to width).map(i => PopCount.atLeast(i, bits)) :+ false.B
    VecInit((0 to width).map(i => atLeast(i) && !atLeast(i + 1))).asUInt
  }
  val walkOH                                                = countOH(io.walkReq)
  val allocOH                                               = countOH(io.allocateReq)
  val stepOH                                                = Mux(io.walk, walkOH, allocOH)
  val walkCount                                             = PopCount(io.walkReq)
  // Prepare all legal advances in parallel. Keep the non-power-of-two wrap
  // in FreeListPtr and rotate a decoded base only once per candidate.
  def advanced(base: FreeListPtr, count: UInt): FreeListPtr =
    Mux1H(UIntToOH(Cat(0.U(1.W), count), width + 1), (0 to width).map(i => base + i.U))
  val restoreBase                                           = Mux(lastCycleSnpt.useSnpt, lastCycleSnapshot, archHeadPtr)
  val redirectedHeadPtr                                     = advanced(restoreBase, walkCount)
  val restoreOH                                             = Mux(lastCycleSnpt.useSnpt, lastCycleSnapshot.toOH, archHeadPtr.toOH)
  val redirectedHeadPtrOH                                   = Mux1H(walkOH, (0 to width).map(n => restoreOH.rotateLeft(n)))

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
  archHeadPtr := Mux(io.commit.isCommit, advanced(archHeadPtr, PopCount(archAlloc)), archHeadPtr)

  // Advance the speculative head for normal allocation or walk recovery.
  val walkAlloc   = io.walk && io.doAllocate
  val normalAlloc = io.canAllocate && io.doAllocate
  val doAllocate  = walkAlloc || normalAlloc
  val numAllocate = Wire(UInt(indexWidth.W))
  numAllocate := Mux(io.walk, PopCount(io.walkReq), PopCount(io.allocateReq))
  val headPtrAllocate   = Mux(lastCycleRedirect, redirectedHeadPtr, Mux1H(stepOH, (0 to width).map(i => headPtr + i.U)))
  val headPtrOHAllocate = Mux(lastCycleRedirect, redirectedHeadPtrOH, Mux1H(stepOH, headPtrOHVec))
  val realDoAllocate    = lastCycleRedirect || (!io.cancelRecovery && !io.redirect && doAllocate)
  assert(headPtrOH === headPtr.toOH, "free-list allocation mask disagrees with the head")
  headPtr   := Mux(realDoAllocate, headPtrAllocate, headPtr)
  headPtrOH := Mux(realDoAllocate, headPtrOHAllocate, headPtrOH)

  // Reclaim physical registers into the free list and advance the tail.
  val lastTailPtr = RegInit(FreeListPtr(size, tailPtrInit._1, tailPtrInit._2))
  val tailPtr     = Wire(new FreeListPtr(size))
  tailPtr           := advanced(lastTailPtr, PopCount(io.freeReq))
  for (i <- 0 until rabCommitWidth) {
    val offset = if (i == 0) 0.U else PopCount(io.freeReq.take(i))
    when(io.freeReq(i)) {
      freeList(advanced(lastTailPtr, offset).value) := io.freePhyReg(i)
    }
  }
  lastTailPtr       := tailPtr
  io.debugFreeCount := CircularQueuePtrHelper.distanceBetween(tailPtr, headPtr)

  // Register the free count before using it for allocation permission to shorten the path.
  val available  = CircularQueuePtrHelper.distanceBetween(tailPtr, headPtr)
  val room       = (0 to width).map(n => available >= (width + n).U)
  assert(stepOH === UIntToOH(numAllocate, width + 1), "free-list allocation count mismatch")
  val canAdvance = Mux1H(stepOH, room)
  io.canAllocate    := RegNext(Mux((walkAlloc && !lastCycleRedirect) || normalAlloc, canAdvance, room.head), false.B)
  // With the head stable this edge also refreshes canAllocate, even for an empty replay.
  io.replaySafeNext := !io.cancelRecovery && !io.redirect && !restorePending && !realDoAllocate
  // During recovery doAllocate is the raw RAB request, independent of the restore pulse.
  io.replayIdle     := !restorePending && !lastCycleRedirect && !io.walk

  for (i <- 0 until rabCommitWidth) {
    when(io.freeReq(i)) {
      assert(io.freePhyReg(i) < physicalRegs.U, "free-list return is outside the physical register file")
      if (physicalRegs == RenameParams.intPhyRegs) {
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
}

/** Integer free list with move elimination. */
class MEFreeList(val params: BundleParams = BundleParams())
    extends BaseFreeList(RenameParams.intFreeListSize, RenameParams.intPhyRegs, params) {

  // Initial entries are {1, 2, ..., size-1, 0}; physical zero is permanently mapped to x0 and never allocated.
  override protected def freeListInit: Seq[UInt] =
    (0 until size).map(i => ((i + 1) % size).U(params.physicalRegWidth.W))

  // The tail points at the final slot, giving an initial freeRegCnt of size - 1.
  override protected def tailPtrInit: (Boolean, Int) = (false, size - 1)

  // Eliminated moves allocate no physical register and do not advance the architectural head.
  override protected def archAllocates(info: RabCommitInfo): Bool = info.rfWen && !info.isMove
}

/** Standard floating-point free list without move elimination. */
class StdFreeList(val params: BundleParams = BundleParams())
    extends BaseFreeList(RenameParams.fpFreeListSize, RenameParams.fpPhyRegs, params) {

  // Free entries start at fpLogicRegs; architectural RAT initially maps logical registers 0-31 to themselves.
  override protected def freeListInit: Seq[UInt] =
    (0 until size).map(i => (i + RenameParams.fpLogicRegs).U(params.physicalRegWidth.W))

  // Initial tail is (flag=true, value=0), giving size free entries across the entire ring.
  override protected def tailPtrInit: (Boolean, Int) = (true, 0)

  // Every FP writer allocates a new register, so its old physical register becomes reclaimable at commit.
  override protected def archAllocates(info: RabCommitInfo): Bool = info.fpWen
}
