// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Scheduler manages homogeneous IQs (design section 5.1): Dispatch enqueue, PRF writeback wakeups, cross-Scheduler
 * IQ wakeups by exuIdx, and DataPath responses/cancellation. MemScheduler also connects LSU feedback/early wakeups
 * and copies STA0 uops to STD0. Following XiangShan's Scheduler base/arithmetic/memory split, the base owns shared
 * wiring and subclasses provide common or extended IO through explicit instantiation.
 */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._

abstract class SchedulerBase[I <: SchedulerIO](
  val params: BundleParams = BundleParams(),
  val schd:   SchedulerParams,
  ioGen:      => I,
  earlyFlush: Boolean,
) extends Module {
  import Scheduler.DispatchPort

  schd.validate(params)
  // Construct concrete IO during base construction rather than reading an uninitialized overridden subclass val.
  final val io: I = IO(ioGen)
  val nextFlush   = Option.when(earlyFlush)(IO(Input(Valid(new ansercore.backend.rename.RenameRedirect(params)))))

  val nEXU = IssueParams.nEXU

  protected val iqs: Seq[IssueQueue] =
    schd.iqs.map(p => Module(new IssueQueue(params, p, earlyFlush)))

  io.perf.zip(iqs).foreach { case (out, iq) => out := iq.io.perf }

  protected val iqByName: Map[String, IssueQueue] =
    schd.iqs.zip(iqs).map { case (p, m) => p.name -> m }.toMap

  protected val dispatchFedPorts: Seq[DispatchPort] = {
    val bases = schd.dispatchIQs.scanLeft(0)(_ + _.numEnq).init
    schd.dispatchIQs.zip(bases).flatMap { case (p, base) =>
      (0 until p.numEnq).map(e => DispatchPort(iqByName(p.name), e, base + e))
    }
  }

  // Default outputs.
  io.iqValidNumVec := 0.U.asTypeOf(io.iqValidNumVec)
  for (i <- 0 until nEXU) {
    io.wakeupOut(i).valid  := false.B
    io.wakeupOut(i).bits   := 0.U.asTypeOf(io.wakeupOut(i).bits)
    io.wbBusyTableWrite(i) := 0.U.asTypeOf(io.wbBusyTableWrite(i))
  }

  // Writeback wakeup.
  val wbWakeups = io.writeBackWakeup

  // Per-IQ connections.
  private val deqPortOffsets = schd.iqs.scanLeft(0)(_ + _.numDeq)
  require(deqPortOffsets.last == schd.numDeqPorts, "dequeue port accounting mismatch")
  schd.iqs.zip(iqs).zip(deqPortOffsets.init).foreach { case ((iqParams, iq), deqBase) =>
    iq.nextFlush.foreach(_ := nextFlush.get)
    iq.io.flush        := io.flush
    iq.io.ldCancel     := io.ldCancel
    iq.io.data0Cancel  := io.fromDataPath.data0Cancel
    iq.io.wakeUpFromWB := VecInit(iqParams.wbWakeUpIndices.map(wbWakeups(_)))
    iqParams.wakeupSourceEXUIdx.zipWithIndex.foreach { case (exuIdx, k) =>
      iq.io.wakeUpFromIQ(k) := io.wakeupIn(exuIdx)
    }

    iqParams.exus.zipWithIndex.foreach { case (exu, d) =>
      val deqPortIdx = deqBase + d
      iq.io.data0Resp(d)       := io.fromDataPath.data0Resp(exu.exuIdx)
      iq.io.data1Resp(d)       := io.fromDataPath.data1Resp(exu.exuIdx)
      iq.io.wbBusyTableRead(d) := io.wbBusyTableRead(exu.exuIdx)
      iq.io.exuBusy(d)         := io.exuBusy(exu.exuIdx)

      io.wbBusyTableWrite(exu.exuIdx) := iq.io.wbBusyTableWrite(d)

      io.hints(deqPortIdx)     := iq.io.hints(d)
      io.deq(deqPortIdx).valid := iq.io.deq(d).valid
      io.deq(deqPortIdx).bits  := iq.io.deq(d).bits
      iq.io.deq(d).ready       := io.deq(deqPortIdx).ready

      io.wakeupOut(exu.exuIdx).valid := iq.io.wakeupToIQ(d).valid
      io.wakeupOut(exu.exuIdx).bits  := iq.io.wakeupToIQ(d).bits

      io.iqValidNumVec(exu.exuIdx) := iq.io.validCntDeqVec(d)
    }
  }

  // Dispatch enqueue.

  /** Bulk-connect one direct Dispatch port; subclasses connect specialized enqueue ports separately. */
  final protected def bulkConnectDispatch(ports: Seq[DispatchPort]): Unit =
    ports.foreach { port =>
      port.iq.io.enq(port.enqSlot) <> io.fromDispatch(port.dispatchPort)
    }

  /** Called at the end of concrete subclass construction to avoid abstract method calls from the base constructor. */
  protected def connectDispatch(): Unit
}

/** Arithmetic Scheduler with bulk-connected direct Dispatch ports. */
final class SchedulerArith(
  params:     BundleParams = BundleParams(),
  schd:       SchedulerParams,
  earlyFlush: Boolean      = false,
) extends SchedulerBase[SchedulerIO](params, schd, new SchedulerIO(params, schd), earlyFlush) {
  require(
    schd.schdType == IntScheduler || schd.schdType == FPScheduler,
    "arithmetic scheduler requires IntScheduler or FPScheduler parameters",
  )
  protected def connectDispatch(): Unit = bulkConnectDispatch(dispatchFedPorts)
  connectDispatch()
}

/** Memory Scheduler with LSU feedback, early load wakeup and atomic STA0-to-STD0 dispatch. */
final class SchedulerMem(
  params:     BundleParams = BundleParams(),
  schd:       SchedulerParams,
  earlyFlush: Boolean      = false,
) extends SchedulerBase[SchedulerMemIO](params, schd, new SchedulerMemIO(params, schd), earlyFlush) {
  require(schd.schdType == MemScheduler, "memory scheduler requires MemScheduler parameters")
  require(params.loadPipelineWidth == IssueParams.loadEXUs.size)

  schd.iqs.zip(iqs).foreach { case (iqParams, iq) =>
    iq.io.memFeedback.foreach { feedback =>
      iqParams.exus.zipWithIndex.foreach { case (exu, d) =>
        val index = IssueParams.memFeedbackEXUs.indexWhere(_.exuIdx == exu.exuIdx)
        require(index >= 0, s"${exu.name} has no LSU feedback port")
        feedback(d) := io.memFeedback(index)
      }
    }
  }

  for ((exu, lane) <- IssueParams.loadEXUs.zipWithIndex) {
    val pipe = Module(new LoadWakeupPipe(params, earlyFlush))
    pipe.nextFlush.foreach(_ := nextFlush.get)
    pipe.io.in := io.loadWakeup(lane)
    pipe.io.flush            := io.flush
    io.wakeupOut(exu.exuIdx) := pipe.io.out
  }

  require(iqByName.contains("STA0"), s"${schd.schdType} must contain STA0")
  require(iqByName.contains("STD0"), s"${schd.schdType} must contain STD0")
  require(
    iqByName("STA0").iq.numEnq == iqByName("STD0").iq.numEnq,
    "STA0/STD0 enqueue width mismatch",
  )

  protected def connectDispatch(): Unit = {
    bulkConnectDispatch(dispatchFedPorts.filterNot(_.iq.iq.name == "STA0"))
    connectSTAToSTD()
  }
  connectDispatch()

  /** Derive an STD0 enqueue uop from STA0. Dispatch store slot0 holds rs1/address and slot1 holds rs2/data. STA retains
    * only the address; STD moves only store data into slot0. Both derive from the original input and each destination
    * port is connected once.
    */
  private def connectSTAToSTD(): Unit = {
    val srcIQ      = iqByName("STA0")
    val dstIQ      = iqByName("STD0")
    val srcSlot    = 1
    val dstSlot    = 0
    val dstNeutral = (0 until params.numSrc).filterNot(_ == dstSlot)
    require(srcSlot < params.numSrc, s"store data slot $srcSlot out of range")

    for (e <- 0 until srcIQ.iq.numEnq) {
      val in = io.fromDispatch(schd.dispatchPortOf("STA0", e))

      // STA does not consume store data; clearing it avoids waiting for that source.
      val staUop = WireInit(in.bits)
      staUop.srcType(srcSlot)  := SrcType.None.U
      staUop.srcState(srcSlot) := SourceState.Ready.U
      val stdUop = makeCopiedUop(in.bits, srcSlot, dstSlot, dstNeutral)

      // Atomic fork: neither child may consume a request unless its peer can too.
      // IQ enqueue ready depends on queue state, not on this valid.
      srcIQ.io.enq(e).valid := in.valid && dstIQ.io.enq(e).ready
      srcIQ.io.enq(e).bits  := staUop
      dstIQ.io.enq(e).valid := in.valid && srcIQ.io.enq(e).ready
      dstIQ.io.enq(e).bits  := stdUop

      // Return ready to Dispatch only when both queues have space.
      in.ready := srcIQ.io.enq(e).ready && dstIQ.io.enq(e).ready
      assert(srcIQ.io.enq(e).fire === in.fire, "STA enqueue must match the store input handshake")
      assert(dstIQ.io.enq(e).fire === in.fire, "STD enqueue must match the store input handshake")
    }
  }

  /** Copy source fields from srcSlot to dstSlot and set neutralized slots to none/ready. */
  private def makeCopiedUop(
    uop:        ScheduleRequest,
    srcSlot:    Int,
    dstSlot:    Int,
    neutralize: Seq[Int] = Nil,
  ): ScheduleRequest = {
    require(srcSlot != dstSlot, "copy slots must differ")
    val out = WireInit(uop)
    out.psrc(dstSlot)              := uop.psrc(srcSlot)
    out.srcType(dstSlot)           := uop.srcType(srcSlot)
    out.srcState(dstSlot)          := uop.srcState(srcSlot)
    out.srcLoadDependency(dstSlot) := uop.srcLoadDependency(srcSlot)
    out.useRegCache.foreach(_(dstSlot) := uop.useRegCache.get(srcSlot))
    out.regCacheIdx.foreach(_(dstSlot) := uop.regCacheIdx.get(srcSlot))
    for (s <- neutralize if s != dstSlot) {
      out.srcType(s)  := SrcType.None.U
      out.srcState(s) := SourceState.Ready.U
    }
    out
  }
}

object Scheduler {

  /** Elaboration-time port mapping, with no added hardware registers. */
  final case class DispatchPort(iq: IssueQueue, enqSlot: Int, dispatchPort: Int)
}
