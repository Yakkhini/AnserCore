// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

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
import ansercore.mem.LoadWakeup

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

object IQWakeupPipePolicy {
  def apply(params: BundleParams): WakeupPipePolicy[IQWakeUp] =
    new WakeupPipePolicy[IQWakeUp] {
      def shouldFlush(bits: IQWakeUp, stage: Int, flush: WakeupFlush): Bool = {
        val redirectFlush = IssueUtils.flushByIndex(bits.robIdx, flush.redirect)
        val loadFlush     = if (stage == 0) false.B else LoadShouldCancel(bits.loadDependency, flush.ldCancel)
        val stageFlush    =
          (if (stage == 1) flush.data0Fail else false.B) ||
            (if (stage == 2) flush.data1Fail else false.B)
        redirectFlush || loadFlush || stageFlush
      }

      def advance(bits: IQWakeUp, stage: Int): IQWakeUp = {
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
  def apply(): WakeupPipePolicy[LoadWakeup] = new WakeupPipePolicy[LoadWakeup] {
    def shouldFlush(bits: LoadWakeup, stage: Int, flush: WakeupFlush): Bool =
      IssueUtils.flushByIndex(bits.robIdx, flush.redirect)

    def advance(bits: LoadWakeup, stage: Int): LoadWakeup = bits
  }
}

class WakeupPipe[T <: Data](
  val depth:  Int,
  val gen:    T,
  val policy: WakeupPipePolicy[T],
  val params: BundleParams = BundleParams(),
  firstStage: Int          = 0,
) extends Module {
  require(firstStage >= 0 && firstStage <= depth)

  val io = IO(new Bundle {
    val flush = Input(new WakeupFlush(params))
    val enq   = Input(Valid(gen))
    val deq   = Output(Valid(gen))
  })

  if (depth == 0) {
    io.deq := io.enq
  } else {
    val valids = io.enq.valid +: Seq.fill(depth - firstStage)(RegInit(false.B))
    val bits   = io.enq.bits +: Seq.fill(depth - firstStage)(Reg(chiselTypeOf(io.enq.bits)))

    for (i <- 0 until depth - firstStage) {
      valids(i + 1) := valids(i) && !policy.shouldFlush(bits(i), i + firstStage, io.flush)
      when(valids(i))(bits(i + 1) := policy.advance(bits(i), i + firstStage))
    }

    // Recheck the output stage so a cancellation arriving on the final cycle cannot escape.
    io.deq.valid := valids.last && !policy.shouldFlush(bits.last, depth, io.flush)
    io.deq.bits  := bits.last
  }
}

/** IQ-specific policy wrapper; the shared core remains payload-agnostic. */
class IQWakeupPipe(val depth: Int, val params: BundleParams = BundleParams(), fromData0: Boolean = false)
    extends Module {
  val io = IO(new Bundle {
    val flush = Input(new WakeupFlush(params))
    val enq   = Input(Valid(new IQWakeUp(params)))
    val deq   = Output(Valid(new IQWakeUp(params)))
  })

  val pipe = Module(
    new WakeupPipe(
      depth,
      new IQWakeUp(params),
      IQWakeupPipePolicy(params),
      params,
      firstStage = if (fromData0) 1 else 0,
    )
  )
  pipe.io.flush := io.flush
  pipe.io.enq := io.enq
  io.deq      := pipe.io.deq
}

/** One registered LSU notification stage, converted to the common IQ wakeup payload. */
class LoadWakeupPipe(val params: BundleParams, earlyFlush: Boolean = false) extends Module {
  val nextFlush = Option.when(earlyFlush)(IO(Input(Valid(new RenameRedirect(params)))))
  val io        = IO(new Bundle {
    val in    = Input(Valid(new LoadWakeup(params)))
    val flush = Input(Valid(new RenameRedirect(params)))
    val out   = Output(Valid(new IQWakeUp(params)))
  })

  val pipe  = Module(
    new WakeupPipe(
      depth  = 1,
      gen    = new LoadWakeup(params),
      policy = LoadWakeupPipePolicy(),
      params = params,
    )
  )
  val flush = WireInit(0.U.asTypeOf(new WakeupFlush(params)))
  flush.redirect := io.flush
  pipe.io.flush  := flush
  pipe.io.enq    := io.in

  io.out.valid       := nextFlush
    .map { r =>
      val live = RegNext(
        io.in.valid && !IssueUtils.flushByIndex(io.in.bits.robIdx, io.flush) &&
          !IssueUtils.flushByIndex(io.in.bits.robIdx, r),
        false.B,
      )
      assert(live === pipe.io.deq.valid, "load wakeup filter changed")
      live
    }
    .getOrElse(pipe.io.deq.valid)
  io.out.bits        := 0.U.asTypeOf(io.out.bits)
  io.out.bits.robIdx := pipe.io.deq.bits.robIdx
  io.out.bits.pdest  := pipe.io.deq.bits.pdest
  io.out.bits.intWen := true.B
}

class MultiWakeupQueue(
  val latencySet: Set[Int],
  val params:     BundleParams = BundleParams(),
  // Stage one already resides in the IQ dequeue register for positive latencies.
  val fromData0:  Boolean      = false,
  earlyFlush:     Boolean      = false,
) extends Module {
  require(latencySet.nonEmpty && latencySet.min >= 0)
  require(latencySet.max <= params.maxLatency, "wakeup latency exceeds the latency field capacity")

  val io = IO(new Bundle {
    val flush = Input(new WakeupFlush(params))
    val enq   = Flipped(Valid(new Bundle {
      val uop       = new IQWakeUp(params)
      val lat       = UInt(log2Ceil(params.maxLatency + 1).W)
      val latencyOH = Option.when(fromData0)(UInt(latencySet.size.W))
    }))
    val deq   = Output(Valid(new IQWakeUp(params)))
  })

  val nextFlush    = Option.when(earlyFlush)(IO(Input(Valid(new RenameRedirect(params)))))
  val killSelected = Option.when(earlyFlush && latencySet.contains(0))(IO(Input(Bool())))
  val sortedLat    = latencySet.toSeq.sorted
  val pipes        = sortedLat.map(d => Module(new IQWakeupPipe(d, params, fromData0 = fromData0)))

  pipes.zip(sortedLat).foreach { case (pipe, lat) =>
    pipe.io.flush := io.flush
    val hit = io.enq.bits.latencyOH.map(_(sortedLat.indexOf(lat))).getOrElse(io.enq.bits.lat === lat.U)
    pipe.io.enq.valid := (if (fromData0) hit else io.enq.valid && hit)
    pipe.io.enq.bits  := io.enq.bits.uop
  }

  io.enq.bits.latencyOH.foreach(mask =>
    assert(io.enq.valid === mask.orR, "predecoded latency must describe a valid request")
  )
  val pipeValid = VecInit(pipes.map(_.io.deq.valid))
  val pipeBits  = VecInit(pipes.zip(sortedLat).map { case (pipe, lat) =>
    val bits = WireInit(pipe.io.deq.bits)
    if (lat > 0) bits.loadDependency := IssueUtils.shiftLoadDependency(pipe.io.deq.bits.loadDependency)
    bits
  })

  val merged    = Mux1H(pipeValid, pipeBits)
  val outValid  = RegInit(false.B)
  val outBits   = Reg(new IQWakeUp(params))
  // Entry has already aged latency0 dependencies for data0; do not shift again.
  // Positive latencies recheck redirect at their pipe output. Only the
  // combinational zero-latency pipe needs a check at this boundary.
  val survivors = sortedLat.zip(pipeValid).map { case (lat, valid) =>
    if (lat == 0) valid && !IssueUtils.flushByIndex(io.enq.bits.uop.robIdx, io.flush.redirect) else valid
  }
  outValid     := survivors.reduce(_ || _)
  assert(
    survivors.reduce(_ || _) === (pipeValid.asUInt.orR && !IssueUtils.flushByIndex(merged.robIdx, io.flush.redirect)),
    "wakeup redirect filter disagrees with selected producer",
  )
  when(pipeValid.asUInt.orR)(outBits := merged)
  val broadcast = outValid && !IssueUtils.flushByIndex(outBits.robIdx, io.flush.redirect)
  // Check each arriving producer in parallel with the output mux. An
  // immediate result is the same transaction as the next Data0 attempt.
  io.deq.valid := nextFlush
    .map { r =>
      val live = sortedLat.indices.map { i =>
        val kill = if (sortedLat(i) == 0) killSelected.get else IssueUtils.flushByIndex(pipeBits(i).robIdx, r)
        survivors(i) && !kill
      }
      val send = RegNext(live.reduce(_ || _), false.B)
      assert(send === broadcast, "wakeup validity changed across redirect")
      send
    }
    .getOrElse(broadcast)
  io.deq.bits  := outBits

  when(PopCount(pipeValid) > 1.U) {
    assert(false.B, "multiple wakeup pipes fire in the same cycle")
  }
}
