/* Generic wakeup pipelines, IQ/load wrappers and multi-latency speculative queues. Issued instructions enter shift
 * pipelines of their fixed latency and broadcast on arrival. Redirect, load cancellation and data0/data1 block
 * remove wakeups. Merged latency paths share one output register; Backend broadcasts combinationally. latency0
 * aligns with producer data0, where receivers filter data0Cancel.
 */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.rename.RenameRedirect
import ansercore.mem.AnsLoadWakeup

class WakeupFlush(val params: BundleParams = BundleParams()) extends Bundle {
  val redirect  = Valid(new RenameRedirect(params))
  val ldCancel  = Vec(params.loadPipelineWidth, new LoadCancel)
  val data0Fail = Bool()
  val data1Fail = Bool()
}

/** Per-payload behavior for the shared, non-stalling wakeup delay pipeline. */
trait WakeupPipePolicy[T <: Data] {
  def shouldFlush(bits: T, stage: Int, flush: WakeupFlush): Bool
  def advance(bits:     T, stage: Int):                     T
}

object IqWakeupPipePolicy {
  def apply(params: BundleParams): WakeupPipePolicy[IqWakeUp] = new WakeupPipePolicy[IqWakeUp] {
    def shouldFlush(bits: IqWakeUp, stage: Int, flush: WakeupFlush): Bool = {
      val redirectFlush = IssueUtils.needFlush(bits.robIdx, flush.redirect)
      val loadFlush     = if (stage == 0) false.B else LoadShouldCancel(bits.loadDependency, flush.ldCancel)
      val stageFlush    =
        (if (stage == 1) flush.data0Fail else false.B) ||
          (if (stage == 2) flush.data1Fail else false.B)
      redirectFlush || loadFlush || stageFlush
    }

    def advance(bits: IqWakeUp, stage: Int): IqWakeUp = {
      if (stage == 0) bits
      else {
        val next = WireInit(bits)
        next.loadDependency := VecInit(
          bits.loadDependency.map(x => (x << 1)(params.loadDependencyWidth - 1, 0))
        )
        next
      }
    }
  }
}

object LoadWakeupPipePolicy {
  def apply(): WakeupPipePolicy[AnsLoadWakeup] = new WakeupPipePolicy[AnsLoadWakeup] {
    def shouldFlush(bits: AnsLoadWakeup, stage: Int, flush: WakeupFlush): Bool =
      IssueUtils.needFlush(bits.robIdx, flush.redirect)

    def advance(bits: AnsLoadWakeup, stage: Int): AnsLoadWakeup = bits
  }
}

class WakeupPipe[T <: Data](
  val depth:  Int,
  val gen:    T,
  val policy: WakeupPipePolicy[T],
  val params: BundleParams = BundleParams(),
) extends Module {
  require(depth >= 0)

  val io = IO(new Bundle {
    val flush = Input(new WakeupFlush(params))
    val enq   = Input(Valid(gen))
    val deq   = Output(Valid(gen))
  })

  if (depth == 0) {
    io.deq := io.enq
  } else {
    val valids = io.enq.valid +: Seq.fill(depth)(RegInit(false.B))
    val bits   = io.enq.bits +: Seq.fill(depth)(Reg(chiselTypeOf(io.enq.bits)))

    for (i <- 0 until depth) {
      valids(i + 1) := valids(i) && !policy.shouldFlush(bits(i), i, io.flush)
      when(valids(i))(bits(i + 1) := policy.advance(bits(i), i))
    }

    // Recheck the output stage so a cancellation arriving on the final cycle cannot escape.
    io.deq.valid := valids.last && !policy.shouldFlush(bits.last, depth, io.flush)
    io.deq.bits  := bits.last
  }
}

/** IQ-specific policy wrapper; the shared core remains payload-agnostic. */
class IqWakeupPipe(val depth: Int, val params: BundleParams = BundleParams()) extends Module {
  val io = IO(new Bundle {
    val flush = Input(new WakeupFlush(params))
    val enq   = Input(Valid(new IqWakeUp(params)))
    val deq   = Output(Valid(new IqWakeUp(params)))
  })

  val pipe = Module(new WakeupPipe(depth, new IqWakeUp(params), IqWakeupPipePolicy(params), params))
  pipe.io.flush := io.flush
  pipe.io.enq   := io.enq
  io.deq        := pipe.io.deq
}

/** One registered LSU notification stage, converted to the common IQ wakeup payload. */
class LoadWakeupPipe(val params: BundleParams) extends Module {
  val io = IO(new Bundle {
    val in    = Input(Valid(new AnsLoadWakeup(params)))
    val flush = Input(Valid(new RenameRedirect(params)))
    val out   = Output(Valid(new IqWakeUp(params)))
  })

  val pipe  = Module(
    new WakeupPipe(
      depth  = 1,
      gen    = new AnsLoadWakeup(params),
      policy = LoadWakeupPipePolicy(),
      params = params,
    )
  )
  val flush = WireInit(0.U.asTypeOf(new WakeupFlush(params)))
  flush.redirect := io.flush
  pipe.io.flush  := flush
  pipe.io.enq    := io.in

  io.out.valid       := pipe.io.deq.valid
  io.out.bits        := 0.U.asTypeOf(io.out.bits)
  io.out.bits.robIdx := pipe.io.deq.bits.robIdx
  io.out.bits.pdest  := pipe.io.deq.bits.pdest
  io.out.bits.intWen := true.B
}

class MultiWakeupQueue(
  val latencySet: Set[Int],
  val params:     BundleParams = BundleParams(),
) extends Module {
  require(latencySet.nonEmpty && latencySet.min >= 0)
  require(latencySet.max <= params.maxLatency, "wakeup latency exceeds the latency field capacity")

  val io = IO(new Bundle {
    val flush = Input(new WakeupFlush(params))
    val enq   = Flipped(Valid(new Bundle {
      val uop = new IqWakeUp(params)
      val lat = UInt(log2Ceil(params.maxLatency + 1).W)
    }))
    val deq   = Output(Valid(new IqWakeUp(params)))
  })

  val sortedLat = latencySet.toSeq.sorted
  val pipes     = sortedLat.map(d => Module(new IqWakeupPipe(d, params)))

  pipes.zip(sortedLat).foreach { case (pipe, lat) =>
    pipe.io.flush     := io.flush
    pipe.io.enq.valid := io.enq.valid && io.enq.bits.lat === lat.U
    pipe.io.enq.bits  := io.enq.bits.uop
  }

  val pipeValid = VecInit(pipes.map(_.io.deq.valid))
  val pipeBits  = VecInit(pipes.zip(sortedLat).map { case (pipe, lat) =>
    val bits = WireInit(pipe.io.deq.bits)
    if (lat > 0) bits.loadDependency := IssueUtils.shiftLoadDependency(pipe.io.deq.bits.loadDependency)
    bits
  })

  val merged   = Mux1H(pipeValid, pipeBits)
  val outValid = RegInit(false.B)
  val outBits  = Reg(new IqWakeUp(params))
  // Entry has already aged latency0 dependencies for data0; do not shift again.
  outValid     := pipeValid.asUInt.orR && !IssueUtils.needFlush(merged.robIdx, io.flush.redirect)
  when(pipeValid.asUInt.orR)(outBits := merged)
  io.deq.valid := outValid && !IssueUtils.needFlush(outBits.robIdx, io.flush.redirect)
  io.deq.bits  := outBits

  when(PopCount(pipeValid) > 1.U) {
    assert(false.B, "multiple wakeup pipes fire in the same cycle")
  }
}
