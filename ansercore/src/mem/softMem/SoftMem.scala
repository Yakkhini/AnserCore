// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem.softMem

import ansercore.backend.Bundles._
import ansercore.backend.exu.ExecKind
import ansercore.backend.issue.{IssueUtils, Load, StoreAddress, StoreData}
import ansercore.mem.{MemBlock, MemFeedbackAction}
import chisel3._
import chisel3.util._

final case class SoftMemParams(instanceId: Int = 0, checkProtocol: Boolean = true)

/** Simulation LSU. The only state outside the model is the registered DPI reply and protocol assertions. */
class SoftMem(params: BundleParams = BundleParams(), val config: SoftMemParams = SoftMemParams())
    extends MemBlock(params) {
  private val m      = io.mem
  private val layout = new SoftMemDpiLayout(params)
  private val dpi    = Module(new SoftMemDpi(layout, config.instanceId))
  dpi.clk := clock
  dpi.rst := reset.asBool
  private def live(robIdx: UInt): Bool = !reset.asBool && !IssueUtils.needFlush(robIdx, m.flush)
  private val c = m.commit
  private val req = m.nonSpecRequest
  private val fence = m.maintenanceRequest

  private val inputs = Seq(
    layout.retire
      .pack(0, "head"  -> c.pendingPtr.toUInt, "count" -> c.deqCount, "loads"           -> c.lcommit, "stores" -> c.scommit),
    layout.redirect
      .pack(0, "valid" -> m.flush.valid, "rob"         -> m.flush.bits.robIdx, "itself" -> m.flush.bits.flushItself),
  ) ++ m.lsqEnq.req.zipWithIndex.map { case (a, i) =>
    val b  = a.bits
    layout.alloc.pack(
      i,
      "valid"  -> a.valid,
      "rob"    -> b.robIdx,
      "uop"    -> b.robUopIdx,
      "lq"     -> b.lqIdx,
      "sq"     -> b.sqIdx,
      "owns"   -> b.allocate,
      "op"     -> b.fuOpType,
      "pdest"  -> b.pdest,
      "intWen" -> b.intWen,
      "fpWen"  -> b.fpWen,
      "aqrl"   -> b.aqrl,
    )
  } ++ m.request.zipWithIndex.map { case (r, i) =>
    val b      = r.bits
    val owns   = layout.roles(i) match {
      case Load         => require(b.kind == ExecKind.Load); 1.U
      case StoreAddress => require(b.kind == ExecKind.STA); Mux(b.atomic.get, 3.U, 2.U)
      case StoreData    => require(b.kind == ExecKind.STD); 2.U
    }
    layout.request.pack(
      i,
      "valid"   -> r.fire,
      "rob"     -> b.robIdx,
      "uop"     -> b.robUopIdx,
      "lq"      -> b.lqIdx.getOrElse(0.U),
      "sq"      -> b.sqIdx.get,
      "owns"    -> owns,
      "op"      -> b.op.getOrElse(0.U),
      "pdest"   -> b.pdest.getOrElse(0.U),
      "intWen"  -> b.wen.getOrElse(false.B),
      "fpWen"   -> b.fpWen.getOrElse(false.B),
      "aqrl"    -> b.aqrl.getOrElse(0.U),
      "operand" -> b.rs1.orElse(b.storeData).get,
      "disp"    -> b.displacement.getOrElse(0.U),
    )
  } ++ Seq(
    layout.grant.pack(0, "valid" -> req.fire, "rob" -> req.bits.robIdx, "uop" -> req.bits.robUopIdx),
    layout.maintenance.pack(
      0,
      "valid"                    -> fence.fire,
      "rob"                      -> fence.bits.robIdx,
      "uop"                      -> fence.bits.robUopIdx,
      "op"                       -> fence.bits.op.get,
      "taken"                    -> m.maintenanceResponse.fire,
    ),
  )
  private val packed = Cat(inputs.reverse)
  require(packed.getWidth == layout.inBits)
  dpi.inputs := packed

  private def read(group: layout.Group, lane: Int = 0): String => UInt = layout.read(dpi.outputs, group, lane) _
  m.request.zipWithIndex.foreach { case (r, i) => r.ready := !reset.asBool && read(layout.ready, i)("valid").asBool }
  m.feedback.zipWithIndex.foreach { case (port, i) =>
    port.responses.zipWithIndex.foreach { case (f, stage) =>
      val v = read(layout.feedback, 2 * i + stage)
      f.valid          := v("valid").asBool && live(v("rob"))
      f.bits.robIdx    := v("rob")
      f.bits.robUopIdx := v("uop")
      f.bits.lqIdx     := v("lq")
      f.bits.sqIdx     := v("sq")
      f.bits.action    := v("action").asTypeOf(MemFeedbackAction())
    }
  }
  for (i <- m.loadResult.indices) {
    val w      = read(layout.wakeup, i)
    val wakeup = m.loadWakeup(i)
    wakeup.valid          := w("valid").asBool && live(w("rob"))
    wakeup.bits.robIdx    := w("rob")
    wakeup.bits.robUopIdx := w("uop")
    wakeup.bits.pdest     := w("pdest")
    val cancel = read(layout.cancel, i)
    m.loadCancel(i).first  := false.B
    m.loadCancel(i).second := cancel("valid").asBool && live(cancel("rob"))
    val v      = read(layout.result, i)
    val result = m.loadResult(i)
    result.valid              := v("valid").asBool && live(v("rob"))
    result.bits.robIdx        := v("rob")
    result.bits.robUopIdx     := v("uop")
    result.bits.pdest         := v("pdest")
    result.bits.intWen        := v("intWen").asBool
    result.bits.fpWen         := v("fpWen").asBool
    result.bits.value         := v("value")
    result.bits.exceptionBits := v("fault")
    result.bits.replayInst    := v("replay").asBool
    result.bits.mmio          := v("mmio").asBool
  }
  m.completion.zipWithIndex.foreach { case (event, i) =>
    val v = read(layout.completion, i)
    event.valid              := v("valid").asBool && live(v("rob"))
    event.bits               := 0.U.asTypeOf(event.bits)
    event.bits.robIdx        := v("rob")
    event.bits.robUopIdx     := v("uop")
    event.bits.completionIdx := v("half")
    event.bits.exceptionBits := v("fault")
    event.bits.faultFinal    := v("fault").orR
    event.bits.trapValue     := v("value")
    event.bits.mmio          := v("mmio").asBool
  }
  m.release.lcommit                    := c.lcommit
  m.release.scommit                    := c.scommit
  m.release.lqCancelCnt                := read(layout.release)("loads")
  m.release.sqCancelCnt                := read(layout.release)("stores")
  private val permission = read(layout.permission)
  req.valid                            := permission("valid").asBool && live(permission("rob"))
  req.bits.robIdx                      := permission("rob")
  req.bits.robUopIdx                   := permission("uop")
  private val done = read(layout.done)
  m.nonSpecDone.valid                  := done("valid").asBool && !reset.asBool
  m.nonSpecDone.bits.robIdx            := done("rob")
  m.nonSpecDone.bits.robUopIdx         := done("uop")
  c.mmioBusy                           := done("mmioBusy").asBool
  private val resp = read(layout.response)
  fence.ready                          := resp("ready").asBool && !reset.asBool
  m.maintenanceResponse.valid          := resp("valid").asBool && !reset.asBool
  m.maintenanceResponse.bits           := 0.U.asTypeOf(m.maintenanceResponse.bits)
  m.maintenanceResponse.bits.robIdx    := resp("rob")
  m.maintenanceResponse.bits.robUopIdx := resp("uop")

  if (config.checkProtocol) SoftMemProtocolCheck(m)
}
