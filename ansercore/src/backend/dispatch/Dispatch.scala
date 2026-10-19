// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Dispatch stage between Rename and IQ (design sections 4.1/4.2). Includes integer/FP BusyTables, integer RegCache
 * tags, shadow LQ/SQ allocation, resource checks, FU-to-IQ routing, load balancing and group handshakes. Scalar
 * RVB23 has no vector LSQ; STD0 consumes no Dispatch enqueue port. BusyTables track load
 * dependencies/cancellation; singleStep retains only a port. Load ties select the lower index, unlike the
 * reference XiangShan comparison matrix.
 */
package ansercore.backend.dispatch

import ansercore.backend.datapath.RegCacheFill
import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.{IssueParams, ScheduleRequest}
import ansercore.backend.rename.{RenameParams, RenameRedirect}

class DispatchIO(val params: BundleParams = BundleParams()) extends Bundle {
  private val laneCount = params.renameWidth
  private val iqSum     = DispatchParams.IQEnqSum
  private val phyWidth  = params.physicalRegWidth

  /** T1 group after fusion patches, used only for early fuType identification ahead of Rename. */
  val renameIn        = Input(Vec(laneCount, Valid(new DispatchPreselect)))
  val fromRename      = Vec(laneCount, Flipped(Decoupled(new DynInst(params))))
  val toRenameAllFire = Output(Bool())
  // All conditions except the joint ROB/RAB reservation, for the upstream hold mux.
  val localGroupReady = Output(Bool())
  val redirect        = Input(Valid(new RenameRedirect(params)))

  val toIssueQueues = Vec(iqSum, Decoupled(new ScheduleRequest(params)))
  val IQValidNumVec = Input(Vec(IssueParams.nExu, UInt(DispatchParams.iqValidNumWidth.W)))

  val enqRob = Flipped(new RobEnqIO(params))
  val lsqEnq = Output(new LsqEnqOut(params))

  val wbPregsInt            = Input(Vec(DispatchParams.nIntWb, Valid(UInt(phyWidth.W))))
  val wbPregsFp             = Input(Vec(DispatchParams.nFpWb, Valid(UInt(phyWidth.W))))
  val wakeUpAll             = Input(new IQWakeUpVec(params))
  val rcFill                =
    Option.when(params.enableRegCache)(Input(Vec(DispatchParams.nIntWb, Valid(new RegCacheFill(params)))))
  val rcAlloc               =
    Option.when(params.enableRegCache)(Output(Vec(params.renameWidth, Valid(UInt(params.physicalRegWidth.W)))))
  val data0CancelToDispatch = Input(Vec(DispatchParams.nExu, new CancelSignal(params)))
  val ldCancel              = Input(Vec(params.loadPipelineWidth, new LoadCancel))
  val fromMem               = Input(new MemToDispatchBundle(params))
  val singleStep            = Input(Bool())

  val debug = Output(new DispatchDebugIO(params))
}

class Dispatch(val params: BundleParams = BundleParams()) extends Module {
  val width     = params.renameWidth
  val numSrc    = params.numSrc
  val numIntSrc = params.numIntSrc
  val numFpSrc  = params.numFpSrc
  val iqNum     = DispatchParams.IQNum
  val enqSum    = DispatchParams.IQEnqSum
  val phyWidth  = params.physicalRegWidth

  val io = IO(new DispatchIO(params))

  def fuBit(fu: Int): Int = Integer.numberOfTrailingZeros(fu)

  // ---- BusyTable ----
  val intBusyTable = Module(
    new BusyTable(
      params,
      numReadPorts    = width * numIntSrc,
      numEntries      = RenameParams.intPhyRegs,
      nWb             = DispatchParams.nIntWb,
      nWakeUp         = DispatchParams.nIntWakeUp + DispatchParams.nMemWakeUp,
      nAlloc          = width,
      nCancel         = DispatchParams.nExu,
      isInt           = true,
      wakeupLoadLanes = (IssueParams.intWakeUpExuIdx ++ IssueParams.memWakeUpExuIdx).map(IssueParams.loadLane),
    )
  )
  val fpBusyTable  = Module(
    new BusyTable(
      params,
      numReadPorts = width * numFpSrc,
      numEntries   = RenameParams.fpPhyRegs,
      nWb          = DispatchParams.nFpWb,
      nWakeUp      = DispatchParams.nFpWakeUp,
      nAlloc       = width,
      nCancel      = DispatchParams.nExu,
      isInt        = false,
    )
  )

  val allocInt = Wire(Vec(width, Valid(UInt(phyWidth.W))))
  val allocFp  = Wire(Vec(width, Valid(UInt(phyWidth.W))))
  for (i <- 0 until width) {
    val uop = io.fromRename(i).bits
    allocInt(i).valid := io.fromRename(i).valid && uop.intWen && !uop.eliminatedMove
    allocInt(i).bits  := uop.pdest
    allocFp(i).valid  := io.fromRename(i).valid && uop.fpWen
    allocFp(i).bits   := uop.pdest
  }

  intBusyTable.io.wbPregs    := io.wbPregsInt
  intBusyTable.io.allocPregs := allocInt
  intBusyTable.io.ldCancel   := io.ldCancel
  intBusyTable.io.cancel     := io.data0CancelToDispatch
  intBusyTable.io.wakeUp     := VecInit(io.wakeUpAll.wakeUpInt ++ io.wakeUpAll.wakeUpMem)

  fpBusyTable.io.wbPregs    := io.wbPregsFp
  fpBusyTable.io.allocPregs := allocFp
  fpBusyTable.io.ldCancel   := io.ldCancel
  fpBusyTable.io.cancel     := io.data0CancelToDispatch
  fpBusyTable.io.wakeUp     := io.wakeUpAll.wakeUpFp

  // ---- RegCacheTagTable ----
  private val rcTagTable = if (params.enableRegCache) {
    val table = Module(new RegCacheTagTable(params, width * numIntSrc, DispatchParams.nIntWb, width))
    table.io.allocPregs := allocInt
    table.io.fill       := io.rcFill.get
    table.io.flush      := io.redirect.valid
    io.rcAlloc.get      := allocInt
    Some(table)
  } else None

  // Assemble uops for IQ, ROB and LSQ.
  // Scalar integer instructions need at most two register sources; only FP FMA needs the third source slot.
  val fromRenameUpdate = Wire(Vec(width, Valid(new ScheduleRequest(params))))
  for (i <- 0 until width) {
    val uop = io.fromRename(i).bits
    fromRenameUpdate(i).bits.fromDyn(uop)
    for (j <- 0 until numSrc) {
      val intReady =
        if (j < numIntSrc) {
          val port = intBusyTable.io.read(i * numIntSrc + j)
          port.req := uop.psrc(j)
          !port.busy
        } else false.B
      val fpReady  =
        if (j < numFpSrc) {
          val port = fpBusyTable.io.read(i * numFpSrc + j)
          port.req := uop.psrc(j)
          !port.busy
        } else false.B

      val ready = Mux(
        SrcType.isInteger(uop.srcType(j)),
        intReady,
        Mux(SrcType.isFloating(uop.srcType(j)), fpReady, true.B),
      )
      fromRenameUpdate(i).bits.srcState(j) := Mux(ready, SourceState.ready.U, SourceState.waiting.U)

      val intDep =
        if (j < numIntSrc) intBusyTable.io.read(i * numIntSrc + j).loadDependency
        else 0.U.asTypeOf(fromRenameUpdate(i).bits.srcLoadDependency(j))
      val fpDep  =
        if (j < numFpSrc) fpBusyTable.io.read(i * numFpSrc + j).loadDependency
        else 0.U.asTypeOf(fromRenameUpdate(i).bits.srcLoadDependency(j))
      fromRenameUpdate(i).bits.srcLoadDependency(j) := Mux(
        SrcType.isInteger(uop.srcType(j)),
        intDep,
        Mux(SrcType.isFloating(uop.srcType(j)), fpDep, 0.U.asTypeOf(intDep)),
      )

      if (params.enableRegCache) {
        if (j < numIntSrc) {
          val rcPort = rcTagTable.get.io.read(i * numIntSrc + j)
          rcPort.ren                                  := io.fromRename(i).valid && SrcType.isInteger(uop.srcType(j))
          rcPort.tag                                  := uop.psrc(j)
          fromRenameUpdate(i).bits.useRegCache.get(j) := rcPort.valid && ready
          fromRenameUpdate(i).bits.regCacheIdx.get(j) := rcPort.addr
        } else {
          fromRenameUpdate(i).bits.useRegCache.get(j) := false.B
          fromRenameUpdate(i).bits.regCacheIdx.get(j) := 0.U
        }
      }
    }
  }

  // ---- LsqEnqCtrl ----
  val lsqCtrl = Module(new LsqEnqCtrl(params))
  lsqCtrl.io.redirect := io.redirect
  lsqCtrl.io.fromMem  := io.fromMem
  for (i <- 0 until width) {
    val in = io.fromRename(i)
    // The allocator prepares indices for all candidates. Only the accepted prefix owns slots.
    lsqCtrl.io.enq.req(i).valid := in.valid && FuType.isMemory(in.bits.fuType)
    lsqCtrl.io.enq.req(i).bits.fromDyn(io.fromRename(i).bits)
    lsqCtrl.io.enq.iqAccept(i)  := !in.valid || in.ready

    fromRenameUpdate(i).bits.lqIdx := lsqCtrl.io.enq.resp(i).lqIdx
    fromRenameUpdate(i).bits.sqIdx := lsqCtrl.io.enq.resp(i).sqIdx
  }
  io.lsqEnq.req       := lsqCtrl.io.toLsq.req

  val lsqCanAccept = lsqCtrl.io.enq.canAccept

  // IQ load-balancing preselection.
  val groups  = DispatchParams.multiIQGroups.toIndexedSeq
  val singles = DispatchParams.singleIQ.toIndexedSeq

  val groupHits = Wire(Vec(groups.size, Vec(width, Bool())))
  for {
    (group, g) <- groups.zipWithIndex
    i          <- 0 until width
  } {
    val sel = group.fuTypes.map(ft => io.renameIn(i).bits.fuType(fuBit(ft))).reduce(_ || _)
    groupHits(g)(i) := io.renameIn(i).valid && sel
  }

  // Each lane independently counts its older peers, before load ranking finishes.
  val groupCounts = groups.indices.map(g => (0 until width).map(i => PopCount(groupHits(g).take(i))))

  // Break ties toward lower indices: lower rows use <= and higher rows use <; row PopCount ranks the dequeue port.
  val compareMatrix: Seq[Seq[Seq[Bool]]] = groups.map { group =>
    val loads = group.exuIdx.map(idx => io.IQValidNumVec(idx))
    val n     = loads.size
    Seq.tabulate(n, n) { (a, b) =>
      if (a == b) false.B
      else if (a < b) loads(a) <= loads(b)
      else loads(a) < loads(b)
    }
  }

  val iqSort: Seq[Seq[Seq[Bool]]] = groups.indices.map { g =>
    val n = groups(g).exuIdx.size
    // rank is this uop's position in its group; m indexes the IQ and compareMatrix(g)(m) records pairwise wins.
    // PopCount counts defeated candidates: the first-ranked candidate wins n-1 comparisons, the second n-2.
    Seq.tabulate(n, n)((rank, m) => PopCount(compareMatrix(g)(m)) === (n - 1 - rank).U)
  }

  // Keep the rank one-hot through the static EXU-to-IQ mapping.
  val laneIQSelect = Wire(Vec(width, Vec(iqNum, Bool())))
  for (i <- 0 until width) {
    val multi  = groups.indices.map { g =>
      val exits  = groups(g).exuIdx
      val rankOH = exits.indices.map { rank =>
        (rank until width by exits.size).map(k => groupCounts(g)(i) === k.U).foldLeft(false.B)(_ || _)
      }
      val lanes  = exits.indices.map { m =>
        val selected = exits.indices.map(rank => rankOH(rank) && iqSort(g)(rank)(m)).reduce(_ || _)
        (groupHits(g)(i) && selected, DispatchParams.exuToIQ(exits(m)))
      }
      lanes
    }.flatten
    val single = singles.map { case (fu, exu) =>
      (io.renameIn(i).bits.fuType(fuBit(fu)), DispatchParams.exuToIQ(exu))
    }
    for (iq <- 0 until iqNum) {
      laneIQSelect(i)(iq) := (multi ++ single)
        .collect { case (hit, target) if target == iq => hit }
        .foldLeft(false.B)(_ || _)
    }
  }

  // Use T1 preselection when accepting a whole group, then clear lanes after their handshakes, as in XiangShan.
  val uopSelIQ = RegInit(VecInit(Seq.fill(width)(VecInit(Seq.fill(iqNum)(false.B)))))
  for (i <- 0 until width) {
    when(io.toRenameAllFire) {
      uopSelIQ(i) := Mux(io.renameIn(i).valid, laneIQSelect(i), 0.U.asTypeOf(laneIQSelect(i)))
    }.elsewhen(io.fromRename(i).fire) {
      uopSelIQ(i) := 0.U.asTypeOf(laneIQSelect(i))
    }
  }

  val matrixWidth    = log2Up(width + 1)
  val uopSelIQMatrix = Wire(Vec(width, Vec(iqNum, UInt(matrixWidth.W))))
  for {
    i  <- 0 until width
    iq <- 0 until iqNum
  } {
    uopSelIQMatrix(i)(iq) := PopCount((0 to i).map(k => uopSelIQ(k)(iq)))
  }

  // All enqueue ports occupied by this lane and earlier lanes must be ready.
  // Otherwise lower-numbered ports would no longer contain older instructions.
  val uopBlockByIQ = VecInit((0 until width).map { i =>
    // Decode demand in parallel with port readiness. Port e is needed once at least e+1 lanes target this IQ.
    VecInit((0 until iqNum).map { iq =>
      val ports    = DispatchParams.iqList(iq).numEnq
      val requests = uopSelIQ.take(i + 1).map(_(iq))
      val busy     = VecInit((0 until ports).map { e =>
        val needed = PopCount.atLeast(e + 1, requests)
        needed && !io.toIssueQueues(DispatchParams.iqEnqPort(iq, e)).ready
      })
      PopCount.atLeast(ports + 1, requests) || busy.asUInt.orR
    }).asUInt.orR
  })

  // Resource checks.
  val isWaitForward        = VecInit(
    (0 until width).map(i => io.fromRename(i).valid && io.fromRename(i).bits.waitForward)
  )
  val waitBlocked          = (0 until width).map { i =>
    val older = io.fromRename.take(i).map(_.valid)
    isWaitForward(i) && VecInit(!io.enqRob.isEmpty +: older).asUInt.orR
  }
  val blockedByWaitForward = VecInit((1 to width).map(i => VecInit(waitBlocked.take(i)).asUInt.orR))

  val isBlockBackward      =
    VecInit((0 until width).map(i => io.fromRename(i).valid && io.fromRename(i).bits.blockBackward))
  val notBlockedByPrevious = VecInit((0 until width).map { i =>
    if (i == 0) true.B else (0 until i).map(k => !isBlockBackward(k)).reduce(_ && _)
  })

  val loadNeed  = VecInit((0 until width).map { i =>
    val fuType = io.fromRename(i).bits.fuType
    io.fromRename(i).valid && (FuType.isLoad(fuType) || FuType.isAtomic(fuType))
  })
  val storeNeed = VecInit((0 until width).map { i =>
    val fuType = io.fromRename(i).bits.fuType
    io.fromRename(i).valid && (FuType.isStore(fuType) || FuType.isAtomic(fuType))
  })

  // Compare prefix demand including this lane strictly against LSQ free counts, as in XiangShan.
  val loadCount  = VecInit((0 until width).map(i => PopCount(loadNeed.take(i + 1))))
  val storeCount = VecInit((0 until width).map(i => PopCount(storeNeed.take(i + 1))))

  // Demands only grow with position. Each nonempty prefix must leave one slot in the corresponding queue.
  val allowDispatch = VecInit((0 until width).map { i =>
    (!loadCount(i).orR || lsqCtrl.io.lqFreeCount > loadCount(i)) &&
    (!storeCount(i).orR || lsqCtrl.io.sqFreeCount > storeCount(i))
  })

  val resourcesReady = !io.redirect.valid && io.enqRob.canAcceptForDispatch && lsqCanAccept
  val localReady     = (0 until width).map(i => allowDispatch(i) && !blockedByWaitForward(i) && notBlockedByPrevious(i))
  for (i <- 0 until width) {
    val in = io.fromRename(i)
    in.ready                  := resourcesReady && localReady(i) && !uopBlockByIQ(i)
    fromRenameUpdate(i).valid := in.fire && !in.bits.eliminatedMove && !in.bits.hasException
    when(in.fire) {
      assert(
        io.fromRename.take(i).map(r => !r.valid || r.ready).foldLeft(true.B)(_ && _),
        "dispatch skipped an older lane",
      )
    }
  }

  // Compute the group grant alongside individual grants. An empty group can
  // always be replaced, including cycles when a shared resource is blocked.
  val valid        = io.fromRename.map(_.valid)
  val noLocalBlock = valid.indices.map(i => !valid(i) || localReady(i)).reduce(_ && _)
  // The group needs only the longest live prefix. Stale selections above
  // its final valid lane must not reserve ports.
  val livePrefix   = valid.indices.map(i => valid.drop(i).reduce(_ || _))
  val noIqBlock    = (0 until iqNum)
    .map { iq =>
      val requests  = valid.indices.map(i => livePrefix(i) && uopSelIQ(i)(iq))
      val ports     = DispatchParams.iqList(iq).numEnq
      val available = (0 until ports)
        .map(e => !PopCount.atLeast(e + 1, requests) || io.toIssueQueues(DispatchParams.iqEnqPort(iq, e)).ready)
      !PopCount.atLeast(ports + 1, requests) && available.reduce(_ && _)
    }
    .reduce(_ && _)
  io.localGroupReady := !io.redirect.valid && lsqCanAccept && noLocalBlock && noIqBlock
  io.toRenameAllFire := !VecInit(valid).asUInt.orR || (resourcesReady && noLocalBlock && noIqBlock)
  assert(
    io.toRenameAllFire === io.fromRename.map(in => !in.valid || in.fire).reduce(_ && _),
    "group admission must match per-lane handshakes",
  )

  // ROB and LSQ enqueue.
  for (i <- 0 until width) {
    val req = io.fromRename(i)
    io.enqRob.needAlloc(i) := io.fromRename(i).valid
    io.enqRob.req(i).valid := req.valid && !io.redirect.valid && lsqCanAccept && localReady(i) && !uopBlockByIQ(i)
    assert(
      (io.enqRob.req(i).valid && io.enqRob.canAcceptForDispatch) === req.fire,
      "ROB and dispatch accepted different lanes",
    )
    io.enqRob.req(i).bits.fromDyn(req.bits)
    when(req.fire && io.enqRob.req(i).bits.group.retireCount > 1.U) {
      assert(
        ansercore.backend.RetireGroupingPolicy.safe(req.bits),
        "unsafe multi-instruction ROB group",
      )
    }
  }

  // IQ outputs.
  // IQ enqueue port e selects the (e+1)th instruction assigned to that IQ through the current lane.
  // This preserves lane-to-port age order, with port 0 oldest.
  for {
    iq <- 0 until iqNum
    e  <- 0 until DispatchParams.iqList(iq).numEnq
  } {
    val port = DispatchParams.iqEnqPort(iq, e)
    val oh   = VecInit((0 until width).map { i =>
      val earlier = uopSelIQ.take(i).map(_(iq))
      uopSelIQ(i)(iq) && PopCount(earlier) === e.U
    })
    assert(PopCount(oh) <= 1.U, "enqueue slot has multiple owners")
    io.toIssueQueues(port).bits := Mux1H(oh, fromRenameUpdate.map(_.bits))
    io.toIssueQueues(port).valid := (oh.asUInt & VecInit(fromRenameUpdate.map(_.valid)).asUInt).orR
  }

  // ---- debug ----
  io.debug.allowDispatch         := allowDispatch
  io.debug.blockedByWaitForward  := blockedByWaitForward
  io.debug.notBlockedByPrevious  := notBlockedByPrevious
  io.debug.uopBlockByIQ          := uopBlockByIQ
  io.debug.lsqCanAccept          := lsqCanAccept
  io.debug.lqFreeCount           := lsqCtrl.io.lqFreeCount
  io.debug.sqFreeCount           := lsqCtrl.io.sqFreeCount
  io.debug.uopSelIQ              := uopSelIQ
  io.debug.uopSelIQMatrix        := uopSelIQMatrix
  io.debug.fromRenameUpdateValid := VecInit((0 until width).map(i => fromRenameUpdate(i).valid))
  io.debug.enqRobReqValid        := VecInit(io.fromRename.map(_.fire))
  io.debug.toIssueQueuesValid    := VecInit((0 until enqSum).map(p => io.toIssueQueues(p).valid))
}
