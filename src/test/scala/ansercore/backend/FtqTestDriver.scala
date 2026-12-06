package ansercore.backend

import chisel3._
import chisel3.util._
import chiseltest._
import ansercore.backend.Bundles._
import ansercore.backend.datapath.AnsFtqBlock
import ansercore.backend.rob.AnsRobFlushInfo
import ansercore.backend.issue.IssueTestUtils.zero

/** Software frontend model. Pointer allocation follows redirects, never the numerical PC. Straight-line blocks cover 16
  * bytes from their dynamic start. Tests with explicit predictions use publish directly.
  */
class FtqTestDriver(
  publishPort: DecoupledIO[AnsFtqBlock],
  restart:     Valid[FtqPtr],
  redirect:    Valid[AnsRobFlushInfo],
  clock:       Clock,
  inputs:      Vec[DecoupledIO[StaticInst]],
  advance:     Option[() => Unit] = None,
) {
  private case class Block(ptr: Int, base: BigInt, end: BigInt)
  private var blocks   = Vector.empty[Block]
  private var history  = Map.empty[Int, BigInt]
  private var next     = 0
  private var expected = Option.empty[BigInt]
  private val entries  = publishPort.bits.ftqPtr.params.ftqEntries
  zero(publishPort.bits)
  publishPort.valid.poke(false.B)

  def observe(): Unit                                                                                            = if (redirect.valid.peek().litToBoolean) {
    require(restart.valid.peek().litToBoolean)
    next     = restart.bits.value.peek().litValue.toInt + (if (restart.bits.flag.peek().litToBoolean) entries else 0)
    expected = Some(redirect.bits.target.peek().litValue)
    blocks   = Vector.empty
  }
  def step(n: Int = 1): Unit                                                                                     = for (_ <- 0 until n) {
    observe()
    advance.fold(clock.step())(_())
  }
  def pcFor(ptr: FtqPtr, offset: UInt): BigInt                                                                   = {
    val index = ptr.value.peek().litValue.toInt + (if (ptr.flag.peek().litToBoolean) entries else 0)
    history(index) + 2 * offset.peek().litValue
  }
  def offset(pc: BigInt): Int                                                                                    = {
    val b = blocks.find(b => pc >= b.base && pc < b.end).get
    ((pc - b.base) / 2).toInt
  }
  def publish(base: BigInt, endOffset: Int, nextPc: BigInt, taken: Boolean = false, fault: Boolean = false): Int = {
    observe()
    expected.foreach(e => require(base == e, s"frontend expected $e, got $base"))
    val held = inputs.map(_.valid.peek().litToBoolean)
    inputs.foreach(_.valid.poke(false.B))
    val p = publishPort.bits
    zero(p)
    p.ftqPtr.value.poke((next % entries).U); p.ftqPtr.flag.poke((next >= entries).B)
    p.base.poke(base.U); p.endOffset.poke(endOffset.U); p.endTaken.poke(taken.B)
    p.predictedNextPc.poke(nextPc.U); p.fetchFaultOnly.poke(fault.B)
    publishPort.valid.poke(true.B)
    var cycles = 0
    while (!publishPort.ready.peek().litToBoolean && cycles < 200) { step(); cycles += 1 }
    require(cycles < 200, "FTQ publication stalled")
    val allocated = next
    step()
    publishPort.valid.poke(false.B)
    inputs.zip(held).foreach { case (in, valid) => in.valid.poke(valid.B) }
    blocks :+= Block(allocated, base, base + 2 * endOffset + 4)
    history += allocated -> base
    next     = (allocated + 1) % (2 * entries)
    expected = Some(nextPc)
    allocated
  }
  def anchor(inst: StaticInst, pc: BigInt): Unit                                                                 = {
    observe()
    if (!blocks.exists(b => pc >= b.base && pc < b.end)) {
      val end = pc + 16
      publish(pc, ((end - pc - 4) / 2).toInt, end)
    }
    val b = blocks.find(b => pc >= b.base && pc < b.end).get
    inst.ftqPtr.value.poke((b.ptr % entries).U); inst.ftqPtr.flag.poke((b.ptr >= entries).B)
    inst.ftqOffset.poke(((pc - b.base) / 2).U)
  }
}
