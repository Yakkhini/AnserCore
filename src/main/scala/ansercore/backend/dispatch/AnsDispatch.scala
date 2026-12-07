/* Dispatch stage between Rename and IQ (design sections 4.1/4.2). Includes integer/FP BusyTables, integer RegCache
 * tags, shadow LQ/SQ allocation, resource checks, FU-to-IQ routing, load balancing and group handshakes. Scalar
 * RVB23 has no vector LSQ; STD0 consumes no Dispatch enqueue port. BusyTables track load
 * dependencies/cancellation; singleStep retains only a port. Load ties select the lower index, unlike the
 * reference XiangShan comparison matrix.
 */
package ansercore.backend.dispatch

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.{AnsIssueParams, AnsScheduleRequest}
import ansercore.backend.rename.{AnsRenameParams, AnsRenameRedirect}

class AnsDispatchIO(val params: BundleParams = BundleParams()) extends Bundle {
  private val laneCount = params.renameWidth
  private val iqSum     = AnsDispatchParams.IQEnqSum
  private val phyWidth  = params.physicalRegWidth

  /** T1 group after fusion patches, used only for early fuType identification ahead of Rename. */
  val renameIn        = Input(Vec(laneCount, Valid(new AnsDispatchPreselect)))
  val fromRename      = Vec(laneCount, Flipped(Decoupled(new DynInst(params))))
  val toRenameAllFire = Output(Bool())
  val redirect        = Input(Valid(new AnsRenameRedirect(params)))

  val toIssueQueues = Vec(iqSum, Decoupled(new AnsScheduleRequest(params)))
  val IQValidNumVec = Input(Vec(AnsIssueParams.nExu, UInt(AnsDispatchParams.iqValidNumWidth.W)))

  val enqRob = Flipped(new AnsRobEnqIO(params))
  val lsqEnq = Output(new AnsLsqEnqOut(params))

  val wbPregsInt            = Input(Vec(AnsDispatchParams.nIntWb, Valid(UInt(phyWidth.W))))
  val wbPregsFp             = Input(Vec(AnsDispatchParams.nFpWb, Valid(UInt(phyWidth.W))))
  val wakeUpAll             = Input(new AnsIQWakeUpVec(params))
  val data0CancelToDispatch = Input(Vec(AnsDispatchParams.nExu, new CancelSignal(params)))
  val ldCancel              = Input(Vec(params.loadPipelineWidth, new LoadCancel))
  val fromMem               = Input(new AnsMemToDispatchBundle(params))
  val singleStep            = Input(Bool())

  val debug = Output(new AnsDispatchDebugIO(params))
}

class AnsDispatch(val params: BundleParams = BundleParams()) extends Module {
  val width     = params.renameWidth
  val numSrc    = params.numSrc
  val numIntSrc = params.numIntSrc
  val numFpSrc  = params.numFpSrc
  val iqNum     = AnsDispatchParams.IQNum
  val enqSum    = AnsDispatchParams.IQEnqSum
  val phyWidth  = params.physicalRegWidth

  val io = IO(new AnsDispatchIO(params))

  def fuBit(fu: Int): Int = Integer.numberOfTrailingZeros(fu)

  io.toRenameAllFire := io.fromRename.map(x => !x.valid || x.fire).reduce(_ && _)

  // ---- BusyTable ----
  val intBusyTable = Module(
    new AnsBusyTable(
      params,
      numReadPorts    = width * numIntSrc,
      numEntries      = AnsRenameParams.intPhyRegs,
      nWb             = AnsDispatchParams.nIntWb,
      nWakeUp         = AnsDispatchParams.nIntWakeUp + AnsDispatchParams.nMemWakeUp,
      nAlloc          = width,
      nCancel         = AnsDispatchParams.nExu,
      isInt           = true,
      wakeupLoadLanes = (AnsIssueParams.intWakeUpExuIdx ++ AnsIssueParams.memWakeUpExuIdx).map(AnsIssueParams.loadLane),
    )
  )
  val fpBusyTable  = Module(
    new AnsBusyTable(
      params,
      numReadPorts = width * numFpSrc,
      numEntries   = AnsRenameParams.fpPhyRegs,
      nWb          = AnsDispatchParams.nFpWb,
      nWakeUp      = AnsDispatchParams.nFpWakeUp,
      nAlloc       = width,
      nCancel      = AnsDispatchParams.nExu,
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
  private val rcTagTable =
    if (params.enableRegCache) {
      val table = Module(
        new AnsRegCacheTagTable(
          params,
          numReadPorts  = width * numIntSrc,
          numWritePorts = AnsDispatchParams.nIntWakeUp + AnsDispatchParams.nMemWakeUp,
          nAlloc        = width,
          nCancel       = AnsDispatchParams.nExu,
        )
      )
      table.io.allocPregs := allocInt
      table.io.ldCancel := io.ldCancel
      table.io.wbPregs  := io.wbPregsInt
      table.io.cancel   := io.data0CancelToDispatch
      for ((port, k) <- table.io.write.zipWithIndex) {
        val wake = (io.wakeUpAll.wakeUpInt ++ io.wakeUpAll.wakeUpMem)(k)
        port.wen            := wake.valid && wake.bits.rfWen && (k < AnsDispatchParams.nIntWakeUp).B
        port.addr           := wake.bits.rcDest.get
        port.tag            := wake.bits.pdest
        port.is0Lat         := wake.bits.is0Lat
        port.loadDependency := wake.bits.loadDependency
      }
      Some(table)
    } else None

  // Assemble uops for IQ, ROB and LSQ.
  // Scalar integer instructions need at most two register sources; only FP FMA needs the third source slot.
  val fromRenameUpdate = Wire(Vec(width, Valid(new AnsScheduleRequest(params))))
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
          fromRenameUpdate(i).bits.useRegCache.get(j) := rcPort.valid
          fromRenameUpdate(i).bits.regCacheIdx.get(j) := rcPort.addr
        } else {
          fromRenameUpdate(i).bits.useRegCache.get(j) := false.B
          fromRenameUpdate(i).bits.regCacheIdx.get(j) := 0.U
        }
      }
    }
  }

  // ---- LsqEnqCtrl ----
  val lsqCtrl = Module(new AnsLsqEnqCtrl(params))
  lsqCtrl.io.redirect := io.redirect
  lsqCtrl.io.fromMem  := io.fromMem
  for (i <- 0 until width) {
    val fire     = io.fromRename(i).fire
    val fuType   = io.fromRename(i).bits.fuType
    val isMem    = FuType.isMemory(fuType)
    val isAtomic = FuType.isAtomic(fuType)

    lsqCtrl.io.enq.needAlloc(i) := Mux(
      !fire,
      0.U,
      Mux(isMem, Mux(isAtomic, 2.U, 1.U), 0.U),
    )
    lsqCtrl.io.enq.req(i).valid := fire && isMem
    lsqCtrl.io.enq.req(i).bits.fromDyn(io.fromRename(i).bits)
    lsqCtrl.io.enq.iqAccept(i)  := !io.fromRename(i).valid || fire

    fromRenameUpdate(i).bits.lqIdx := lsqCtrl.io.enq.resp(i).lqIdx
    fromRenameUpdate(i).bits.sqIdx := lsqCtrl.io.enq.resp(i).sqIdx
  }
  io.lsqEnq.req       := lsqCtrl.io.toLsq.req

  val lsqCanAccept = lsqCtrl.io.enq.canAccept

  // IQ load-balancing preselection.
  val groups  = AnsDispatchParams.multiIQGroups.toIndexedSeq
  val singles = AnsDispatchParams.singleIQ.toIndexedSeq

  val groupHits = Wire(Vec(groups.size, Vec(width, Bool())))
  for {
    (group, g) <- groups.zipWithIndex
    i          <- 0 until width
  } {
    val sel = group.fuTypes.map(ft => io.renameIn(i).bits.fuType(fuBit(ft))).reduce(_ || _)
    groupHits(g)(i) := io.renameIn(i).valid && sel
  }

  // Count earlier uops of this group to assign the load-balancing rank.
  val groupCounts = Wire(Vec(groups.size, Vec(width, UInt(log2Up(width).W))))
  for (g <- groups.indices) {
    groupCounts(g)(0) := 0.U
    for (i <- 1 until width) {
      groupCounts(g)(i) := groupCounts(g)(i - 1) + groupHits(g)(i - 1).asUInt
    }
  }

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

  // Map rank to dequeue port, then to the IQ owning that port.
  val iqAtRank: Seq[Vec[UInt]] = groups.indices.map { g =>
    val n = groups(g).exuIdx.size
    VecInit(
      Seq.tabulate(n)(rank => Mux1H(iqSort(g)(rank).zip(groups(g).exuIdx.map(e => AnsDispatchParams.exuToIQ(e).U))))
    )
  }

  val laneIQSelect = Wire(Vec(width, Vec(iqNum, Bool())))
  for (i <- 0 until width) {
    val chosenPerGroup = groups.indices.map { g =>
      val n    = groups(g).exuIdx.size
      val cnt  = groupCounts(g)(i)
      val rank = Mux(cnt >= n.U, cnt - n.U, cnt)
      iqAtRank(g)(rank(log2Up(n) - 1, 0))
    }
    val singleHits     = singles.map { case (fu, exu) =>
      (io.renameIn(i).bits.fuType(fuBit(fu)), AnsDispatchParams.exuToIQ(exu).U)
    }
    for (iq <- 0 until iqNum) {
      val multiHit  = groups.indices.map(g => groupHits(g)(i) && chosenPerGroup(g) === iq.U).reduce(_ || _)
      val singleHit = singleHits.map { case (hit, target) => hit && target === iq.U }.reduce(_ || _)
      laneIQSelect(i)(iq) := multiHit || singleHit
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
  val uopBlockByIQ = Wire(Vec(width, Bool()))
  for (i <- 0 until width) {
    uopBlockByIQ(i) := (0 until iqNum)
      .map { iq =>
        val cnt      = uopSelIQMatrix(i)(iq)
        val portBusy = (0 until AnsDispatchParams.iqList(iq).numEnq)
          .map(e => (cnt > e.U) && !io.toIssueQueues(AnsDispatchParams.iqEnqPort(iq, e)).ready)
          .reduce(_ || _)
        cnt > AnsDispatchParams.iqList(iq).numEnq.U || portBusy
      }
      .reduce(_ || _)
  }

  // Resource checks.
  val isWaitForward        = VecInit(
    (0 until width).map(i => io.fromRename(i).valid && io.fromRename(i).bits.waitForward)
  )
  val blockedByWaitForward = Wire(Vec(width, Bool()))
  blockedByWaitForward(0) := !io.enqRob.isEmpty && isWaitForward(0)
  for (i <- 1 until width) {
    val previousValid = VecInit((0 until i).map(k => io.fromRename(k).valid)).asUInt.orR
    blockedByWaitForward(i) := blockedByWaitForward(i - 1) ||
      ((!io.enqRob.isEmpty || previousValid) && isWaitForward(i))
  }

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

  val allowDispatch = Wire(Vec(width, Bool()))
  for (i <- 0 until width) {
    val previous   = if (i == 0) true.B else allowDispatch(i - 1)
    val lqOk       = lsqCtrl.io.lqFreeCount > loadCount(i)
    val sqOk       = lsqCtrl.io.sqFreeCount > storeCount(i)
    val resourceOk = Mux(
      loadNeed(i) && storeNeed(i),
      lqOk && sqOk,
      Mux(loadNeed(i), lqOk, Mux(storeNeed(i), sqOk, true.B)),
    )
    allowDispatch(i) := resourceOk && previous
  }

  val thisCanActualOut = Wire(Vec(width, Bool()))
  for (i <- 0 until width) {
    thisCanActualOut(i) := !io.redirect.valid && !blockedByWaitForward(i) &&
      notBlockedByPrevious(i) && io.enqRob.canAcceptForDispatch
  }

  // Whole-group handshake.
  for (i <- 0 until width) {
    val fire = allowDispatch(i) && !uopBlockByIQ(i) && thisCanActualOut(i) && lsqCanAccept
    io.fromRename(i).ready    := fire
    fromRenameUpdate(i).valid := io.fromRename(i).valid && fire &&
      !io.fromRename(i).bits.eliminatedMove && !io.fromRename(i).bits.hasException
  }

  // ROB and LSQ enqueue.
  for (i <- 0 until width) {
    val req = io.fromRename(i)
    io.enqRob.needAlloc(i) := io.fromRename(i).valid
    io.enqRob.req(i).valid := io.fromRename(i).fire
    io.enqRob.req(i).bits.fromDyn(req.bits)
    when(io.enqRob.req(i).valid && io.enqRob.req(i).bits.group.retireCount > 1.U) {
      assert(
        ansercore.backend.AnsRetireGroupingPolicy.safe(req.bits),
        "unsafe multi-instruction ROB group",
      )
    }
  }

  // IQ outputs.
  // IQ enqueue port e selects the (e+1)th instruction assigned to that IQ through the current lane.
  // This preserves lane-to-port age order, with port 0 oldest.
  for {
    iq <- 0 until iqNum
    e  <- 0 until AnsDispatchParams.iqList(iq).numEnq
  } {
    val port = AnsDispatchParams.iqEnqPort(iq, e)
    val oh   = VecInit((0 until width).map(i => uopSelIQMatrix(i)(iq) === (e + 1).U))
    val hit  = oh.asUInt.orR
    io.toIssueQueues(port).bits  := PriorityMux(oh, fromRenameUpdate.map(_.bits))
    io.toIssueQueues(port).valid := Mux(hit, PriorityMux(oh, fromRenameUpdate.map(_.valid)), false.B)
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
  io.debug.enqRobReqValid        := VecInit((0 until width).map(i => io.enqRob.req(i).valid))
  io.debug.toIssueQueuesValid    := VecInit((0 until enqSum).map(p => io.toIssueQueues(p).valid))
}
