/* Generic wakeup pipelines, IQ/load wrappers and multi-latency speculative queues. Issued instructions enter shift
 * pipelines of their fixed latency and broadcast on arrival. Redirect, load cancellation and data0/data1 block
 * remove wakeups. Merged latency paths share one output register; Backend broadcasts combinationally. latency0
 * aligns with producer data0, where receivers filter data0Cancel.
 */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.rename.AnsRenameRedirect
import ansercore.mem.AnsLoadWakeup

class AnsWakeupFlush(val params: BundleParams = BundleParams()) extends Bundle {
  val redirect  = Valid(new AnsRenameRedirect(params))
  val ldCancel  = Vec(params.loadPipelineWidth, new LoadCancel)
  val data0Fail = Bool()
  val data1Fail = Bool()
}

/** Per-payload behavior for the shared, non-stalling wakeup delay pipeline. */
trait AnsWakeupPipePolicy[T <: Data] {
  def shouldFlush(bits: T, stage: Int, flush: AnsWakeupFlush): Bool
  def advance(bits:     T, stage: Int):                        T
}

object AnsIqWakeupPipePolicy {
  def apply(params: BundleParams): AnsWakeupPipePolicy[AnsIqWakeUp] = new AnsWakeupPipePolicy[AnsIqWakeUp] {
    def shouldFlush(bits: AnsIqWakeUp, stage: Int, flush: AnsWakeupFlush): Bool = {
      val redirectFlush = AnsIssueUtils.needFlush(bits.robIdx, flush.redirect)
      val loadFlush     = if (stage == 0) false.B else LoadShouldCancel(bits.loadDependency, flush.ldCancel)
      val stageFlush    =
        (if (stage == 1) flush.data0Fail else false.B) ||
          (if (stage == 2) flush.data1Fail else false.B)
      redirectFlush || loadFlush || stageFlush
    }

    def advance(bits: AnsIqWakeUp, stage: Int): AnsIqWakeUp = {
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

object AnsLoadWakeupPipePolicy {
  def apply(): AnsWakeupPipePolicy[AnsLoadWakeup] = new AnsWakeupPipePolicy[AnsLoadWakeup] {
    def shouldFlush(bits: AnsLoadWakeup, stage: Int, flush: AnsWakeupFlush): Bool =
      AnsIssueUtils.needFlush(bits.robIdx, flush.redirect)

    def advance(bits: AnsLoadWakeup, stage: Int): AnsLoadWakeup = bits
  }
}

class AnsWakeupPipe[T <: Data](
  val depth:  Int,
  val gen:    T,
  val policy: AnsWakeupPipePolicy[T],
  val params: BundleParams = BundleParams(),
) extends Module {
  require(depth >= 0)

  val io = IO(new Bundle {
    val flush = Input(new AnsWakeupFlush(params))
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
class AnsIqWakeupPipe(val depth: Int, val params: BundleParams = BundleParams()) extends Module {
  val io = IO(new Bundle {
    val flush = Input(new AnsWakeupFlush(params))
    val enq   = Input(Valid(new AnsIqWakeUp(params)))
    val deq   = Output(Valid(new AnsIqWakeUp(params)))
  })

  val pipe = Module(new AnsWakeupPipe(depth, new AnsIqWakeUp(params), AnsIqWakeupPipePolicy(params), params))
  pipe.io.flush := io.flush
  pipe.io.enq   := io.enq
  io.deq        := pipe.io.deq
}

/** One registered LSU notification stage, converted to the common IQ wakeup payload. */
class AnsLoadWakeupPipe(val params: BundleParams) extends Module {
  val io = IO(new Bundle {
    val in    = Input(Valid(new AnsLoadWakeup(params)))
    val flush = Input(Valid(new AnsRenameRedirect(params)))
    val out   = Output(Valid(new AnsIqWakeUp(params)))
  })

  val pipe  = Module(
    new AnsWakeupPipe(
      depth  = 1,
      gen    = new AnsLoadWakeup(params),
      policy = AnsLoadWakeupPipePolicy(),
      params = params,
    )
  )
  val flush = WireInit(0.U.asTypeOf(new AnsWakeupFlush(params)))
  flush.redirect := io.flush
  pipe.io.flush  := flush
  pipe.io.enq    := io.in

  io.out.valid       := pipe.io.deq.valid
  io.out.bits        := 0.U.asTypeOf(io.out.bits)
  io.out.bits.robIdx := pipe.io.deq.bits.robIdx
  io.out.bits.pdest  := pipe.io.deq.bits.pdest
  io.out.bits.intWen := true.B
}

class AnsMultiWakeupQueue(
  val latencySet: Set[Int],
  val params:     BundleParams = BundleParams(),
) extends Module {
  require(latencySet.nonEmpty && latencySet.min >= 0)
  require(latencySet.max <= params.maxLatency, "wakeup latency exceeds the latency field capacity")

  val io = IO(new Bundle {
    val flush = Input(new AnsWakeupFlush(params))
    val enq   = Flipped(Valid(new Bundle {
      val uop = new AnsIqWakeUp(params)
      val lat = UInt(log2Ceil(params.maxLatency + 1).W)
    }))
    val deq   = Output(Valid(new AnsIqWakeUp(params)))
  })

  val sortedLat = latencySet.toSeq.sorted
  val pipes     = sortedLat.map(d => Module(new AnsIqWakeupPipe(d, params)))

  pipes.zip(sortedLat).foreach { case (pipe, lat) =>
    pipe.io.flush     := io.flush
    pipe.io.enq.valid := io.enq.valid && io.enq.bits.lat === lat.U
    pipe.io.enq.bits  := io.enq.bits.uop
  }

  val pipeValid = VecInit(pipes.map(_.io.deq.valid))
  val pipeBits  = VecInit(pipes.zip(sortedLat).map { case (pipe, lat) =>
    val bits = WireInit(pipe.io.deq.bits)
    if (lat > 0) bits.loadDependency := AnsIssueUtils.shiftLoadDependency(pipe.io.deq.bits.loadDependency)
    bits
  })

  val merged   = Mux1H(pipeValid, pipeBits)
  val outValid = RegInit(false.B)
  val outBits  = Reg(new AnsIqWakeUp(params))
  // Entry has already aged latency0 dependencies for data0; do not shift again.
  outValid     := pipeValid.asUInt.orR && !AnsIssueUtils.needFlush(merged.robIdx, io.flush.redirect)
  when(pipeValid.asUInt.orR)(outBits := merged)
  io.deq.valid := outValid && !AnsIssueUtils.needFlush(outBits.robIdx, io.flush.redirect)
  io.deq.bits  := outBits

  when(PopCount(pipeValid) > 1.U) {
    assert(false.B, "multiple wakeup pipes fire in the same cycle")
  }
}
