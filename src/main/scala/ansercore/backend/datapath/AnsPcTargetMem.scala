package ansercore.backend.datapath

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._
import ansercore.backend.rob.AnsRobFlushInfo
import ansercore.utils._

/** One owner of the published FTQ interval. All reads capture before release; redirects never wait for publication. */
class AnsPcTargetMem(val params: BundleParams = BundleParams()) extends Module with HasCircularQueuePtrHelper {
  require(params.pcWidth == 64 && params.xlen == 64)
  val io           = IO(new Bundle {
    val publish            = Flipped(Decoupled(new AnsFtqBlock(params)))
    val redirect           = Input(Valid(new AnsRobFlushInfo(params)))
    val restart            = Output(Valid(new FtqPtr(params)))
    val read               = Vec(3, new AnsPcTargetReadPort(params))
    val bju                = new AnsBjuPcReadPort(params)
    val retire             = Input(Valid(new AnsRetirePcQuery(params)))
    val response           = Output(Valid(UInt(params.pcWidth.W)))
    val xretTarget         = Input(Valid(new AnsXretTarget(params)))
    val xretTargetConsumed = Output(Valid(UInt(params.robIndexWidth.W)))
  })
  val base         = Reg(Vec(params.ftqEntries, new AnsCompactPc()))
  val tag          = Reg(Vec(params.ftqEntries, Bool()))
  val valid        = RegInit(VecInit(Seq.fill(params.ftqEntries)(false.B)))
  val endOffset    = Reg(Vec(params.ftqEntries, UInt(params.ftqOffsetWidth.W)))
  val endTaken     = Reg(Vec(params.ftqEntries, Bool()))
  val head         = RegInit(0.U.asTypeOf(new FtqPtr(params)))
  val tail         = RegInit(0.U.asTypeOf(new FtqPtr(params)))
  val newest       = tail - 1.U
  val newestTarget = Reg(UInt(params.pcWidth.W))
  val chainValid   = RegInit(false.B)
  val faultBase    = Reg(UInt(params.pcWidth.W))
  val faultPtr     = Reg(new FtqPtr(params))
  val faultValid   = RegInit(false.B)

  def live(ptr: FtqPtr): Bool                              = valid(ptr.value) && tag(ptr.value) === ptr.flag
  def fullBase(ptr: FtqPtr): UInt                          =
    Mux(faultValid && ptr === faultPtr, faultBase, base(ptr.value).expand)
  def pc(ptr:   FtqPtr, offset: UInt): UInt                = fullBase(ptr) + (offset << 1)
  def nextBlock(ptr: FtqPtr, enable: Bool): UInt           = {
    when(enable && ptr =/= newest)(assert(live(ptr.next), "missing published FTQ successor"))
    Mux(ptr === newest, newestTarget, fullBase(ptr.next))
  }
  def check(ptr: FtqPtr, offset: UInt, enable: Bool): Unit = when(enable) {
    assert(live(ptr), "PC query has no live FTQ owner")
    assert(offset <= endOffset(ptr.value), "PC query beyond the corrected block end")
  }
  io.read.foreach { r =>
    check(r.ftqPtr, r.ftqOffset, r.valid)
    when(r.valid)(assert(!(faultValid && r.ftqPtr === faultPtr), "fault token cannot execute"))
    r.pc := RegEnable(pc(r.ftqPtr, r.ftqOffset), r.valid)
  }
  val b                                                    = io.bju
  check(b.ftqPtr, b.ftqOffset, b.valid)
  when(b.valid)(assert(!(faultValid && b.ftqPtr === faultPtr), "fault token cannot execute"))
  val bEnd                                                 = b.ftqOffset === endOffset(b.ftqPtr.value)
  b.pc := RegEnable(pc(b.ftqPtr, b.ftqOffset), b.valid)
  b.predictedTaken := RegEnable(bEnd && endTaken(b.ftqPtr.value), b.valid)
  b.predictedNext := RegEnable(
    Mux(bEnd, nextBlock(b.ftqPtr, b.valid && bEnd), pc(b.ftqPtr, b.ftqOffset) + Mux(b.isRvc, 2.U, 4.U)),
    b.valid,
  )

  val q             = io.retire.bits
  val xretTargetHit = io.xretTarget.valid && io.xretTarget.bits.robIdx === q.robIdx && q.successor
  val atEnd         = q.ftqOffset === endOffset(q.ftqPtr.value)
  check(q.ftqPtr, q.ftqOffset, io.retire.valid)
  val ordinaryNext  = Mux(
    atEnd,
    nextBlock(q.ftqPtr, io.retire.valid && q.successor && atEnd && !xretTargetHit),
    pc(q.ftqPtr, q.ftqOffset) + Mux(q.isRvc, 2.U, 4.U),
  )
  val answer        = Mux(q.successor, Mux(xretTargetHit, io.xretTarget.bits.target, ordinaryNext), pc(q.ftqPtr, q.ftqOffset))
  io.response.valid           := RegNext(io.retire.valid, false.B)
  io.response.bits            := RegEnable(answer, io.retire.valid)
  io.xretTargetConsumed.valid := io.retire.valid && xretTargetHit
  io.xretTargetConsumed.bits  := q.robIdx
  val release    = io.retire.valid && q.successor
  val releaseEnd = Mux(atEnd, q.ftqPtr.next, q.ftqPtr)
  when(release)(head := releaseEnd)

  val redirect = io.redirect.bits
  val branch   = io.redirect.valid && redirect.isBranch
  io.restart.valid := io.redirect.valid
  io.restart.bits  := Mux(redirect.isBranch, redirect.ftqPtr.next, tail)
  io.publish.ready := !io.redirect.valid && !isFull(tail, head) && !faultValid
  val incoming = io.publish.bits
  val compact  = AnsAddress.canPack(incoming.base)
  when(io.publish.fire) {
    assert(incoming.ftqPtr === tail, "FTQ publication must follow its dynamic allocation pointer")
    when(chainValid)(assert(incoming.base === newestTarget, "FTQ publication changed the predicted successor"))
    when(!incoming.fetchFaultOnly && !incoming.endTaken) {
      assert(
        incoming.predictedNextPc === incoming.base + (incoming.endOffset << 1) + Mux(incoming.endIsRvc, 2.U, 4.U),
        "non-taken block must have a sequential successor",
      )
    }
    assert(compact || incoming.fetchFaultOnly, "unrepresentable PC requires a fetch fault token")
    when(incoming.fetchFaultOnly)(assert(incoming.endOffset === 0.U, "fault block contains one token"))
    base(tail.value)      := AnsAddress.pack(incoming.base)
    tag(tail.value)       := tail.flag
    endOffset(tail.value) := incoming.endOffset
    endTaken(tail.value)  := incoming.endTaken
    tail                  := tail.next
    newestTarget          := incoming.predictedNextPc
    chainValid            := true.B
    when(!compact) { faultValid := true.B; faultPtr := tail; faultBase := incoming.base }
  }
  for (row <- 0 until params.ftqEntries) {
    val ptr           = FtqPtr(tag(row), row.U, params)
    val retired       = release && ptr.isBefore(releaseEnd)
    val killed        = io.redirect.valid && (!redirect.isBranch || ptr.isAfter(redirect.ftqPtr))
    when(valid(row) && (retired || killed))(valid(row)       := false.B)
    when(io.publish.fire && tail.value === row.U)(valid(row) := true.B)
  }
  when(
    faultValid && ((release && faultPtr.isBefore(releaseEnd)) ||
      (io.redirect.valid && (!redirect.isBranch || faultPtr.isAfter(redirect.ftqPtr))))
  ) {
    faultValid := false.B
  }
  when(io.redirect.valid) {
    newestTarget := redirect.target
    chainValid   := true.B
    when(branch) {
      assert(live(redirect.ftqPtr), "branch correction lost its FTQ block")
      endOffset(redirect.ftqPtr.value) := redirect.ftqOffset
      endTaken(redirect.ftqPtr.value)  := redirect.taken
      tail                             := redirect.ftqPtr.next
    }.otherwise {
      head := tail
    }
  }
}
