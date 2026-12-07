package ansercore.backend

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.issue.IssueTestUtils.zero

/** Observe real handshakes without changing the production datapath or its interfaces. */
private class AnsCsrRefetchObservedBackend extends AnsBackend() {
  val dispatch = IO(
    Output(
      Vec(
        ctrlBlock.io.toIssueQueues.size,
        Valid(new Bundle {
          val ftqPtr = new ansercore.backend.Bundles.FtqPtr(params)
          val offset = UInt(params.ftqOffsetWidth.W)
          val pdest  = UInt(params.physicalRegWidth.W)
        }),
      )
    )
  )
  for ((event, request) <- dispatch.zip(ctrlBlock.io.toIssueQueues)) {
    event.valid       := request.fire
    event.bits.ftqPtr := request.bits.ftqPtr
    event.bits.offset := request.bits.ftqOffset
    event.bits.pdest  := request.bits.pdest
  }
  val writes   = IO(Output(chiselTypeOf(wbDp.io.toIntRf)))
  writes := wbDp.io.toIntRf
}

/** Same instruction feeder before and after the RTL change; a redirect refills on the next cycle. */
class AnsCsrRefetchSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private case class Instruction(pc: Int, bits: BigInt)
  private case class Measurement(cycles: Int, redirects: Int, recovering: Int, gaps: Vector[Int])
  private def addi(rd: Int, rs: Int, immediate: Int): BigInt =
    (BigInt(immediate & 0xfff) << 20) | (rs << 15) | (rd << 7) | 0x13
  private def csrw(address: Int, rs: Int): BigInt            =
    (BigInt(address) << 20) | (rs << 15) | (1 << 12) | 0x73
  // Baseline mode changes only test expectations, never hardware. Normal regression requires no refetch.
  private val baseline                                       = sys.env.get("ANSER_CSR_BASELINE").contains("1")

  behavior of "CSR selective refetch"
  for (count <- Seq(1, 3)) {
    it should s"continue after $count configuration writes without discarding the younger instruction" in {
      test(new AnsCsrRefetchObservedBackend).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
        val ftq = new FtqTestDriver(d.io.ftqPublish, d.io.ftqRestartPtr, d.io.frontendRedirect, d.clock, d.io.in)
        d.io.in.foreach { x => x.valid.poke(false.B); zero(x.bits) }
        zero(d.io.platform); zero(d.io.bootPc)
        zero(d.io.mem.feedback); zero(d.io.mem.loadWakeup); zero(d.io.mem.loadCancel)
        zero(d.io.mem.loadResult); zero(d.io.mem.completion); zero(d.io.mem.release)
        d.io.mem.commit.mmioBusy.poke(false.B); d.io.mem.request.foreach(_.ready.poke(false.B))
        d.io.mem.nonSpecRequest.valid.poke(false.B); zero(d.io.mem.nonSpecRequest.bits); zero(d.io.mem.nonSpecDone)
        d.io.mem.maintenanceResponse.valid.poke(false.B); zero(d.io.mem.maintenanceResponse.bits)
        d.io.mem.maintenanceRequest.ready.poke(false.B)
        d.reset.poke(true.B); ftq.step(2); d.reset.poke(false.B)
        d.io.bootPc.valid.poke(true.B); d.io.bootPc.bits.poke(0x1000.U); ftq.step(4)
        d.io.bootPc.valid.poke(false.B)

        def run(program: Vector[Instruction], csrPcs: Set[Int], expectedLastValue: Int): Measurement = {
          program.foreach(i => ftq.anchor(d.io.in(0).bits, i.pc))
          var next            = 0
          var retired         = 0
          var cycle           = 0
          var redirects       = 0
          var recovering      = 0
          var completionCycle = -1
          var retirement      = Map.empty[Int, Int]
          var dispatches      = Map.empty[Int, Vector[Int]]
          var finalDest       = Option.empty[BigInt]
          var finalWrites     = Vector.empty[BigInt]
          while ((retired < program.size || d.io.debug.rob.recovering.peek().litToBoolean) && cycle < 500) {
            d.io.in.foreach { x => x.valid.poke(false.B); zero(x.bits) }
            val redirect = d.io.frontendRedirect.valid.peek().litToBoolean
            if (redirect) {
              d.io.frontendRedirect.bits.isInterrupt.expect(false.B)
              d.io.frontendRedirect.bits.replayInst.expect(false.B)
              val target = d.io.frontendRedirect.bits.target.peek().litValue.toInt
              next = program.indexWhere(_.pc == target)
              withClue(s"unexpected redirect to $target: ")(next should be >= 0)
              redirects += 1
            } else {
              val packet   = program.drop(next).take(d.io.in.size)
              for ((instruction, lane) <- packet.zipWithIndex) {
                d.io.in(lane).valid.poke(true.B)

                ftq.anchor(d.io.in(lane).bits, instruction.pc)
                d.io.in(lane).bits.instr.poke(instruction.bits.U)
              }
              val accepted = packet.indices.count(i => d.io.in(i).ready.peek().litToBoolean)
              accepted should (be(0).or(be(packet.size)))
              next += accepted
            }
            if (d.io.debug.rob.recovering.peek().litToBoolean) recovering += 1
            for (event <- d.dispatch if event.valid.peek().litToBoolean) {
              val pc = ftq.pcFor(event.bits.ftqPtr, event.bits.offset).toInt
              dispatches += pc -> (dispatches.getOrElse(pc, Vector.empty) :+ cycle)
              if (pc == program.last.pc) finalDest = Some(event.bits.pdest.peek().litValue)
            }
            for (write <- d.writes if write.wen.peek().litToBoolean && finalDest.contains(write.addr.peek().litValue)) {
              finalWrites :+= write.data.peek().litValue
            }
            val retiring = d.io.debug.robCommits.commitValid
              .zip(d.io.debug.robCommits.info)
              .filter(_._1.peek().litToBoolean)
              .map(_._2.retireCount.peek().litValue.toInt)
              .sum
            if (retiring > 0) {
              retired + retiring should be <= program.size
              val firstGroupSize = d.io.debug.robCommits.info(0).retireCount.peek().litValue.toInt
              d.io.debug.rob.head.ftqOffset.expect(ftq.offset(program(retired + firstGroupSize - 1).pc).U)
              program.slice(retired, retired + retiring).foreach(i => retirement += i.pc -> cycle)
              retired += retiring
              if (retired == program.size) completionCycle = cycle
            }
            ftq.step(); cycle += 1
          }
          cycle should be < 500
          retired shouldBe program.size
          d.io.in.foreach(_.valid.poke(false.B))
          for (_ <- 0 until 12) {
            d.io.frontendRedirect.valid.expect(false.B)
            d.io.debug.robCommits.commitValid.foreach(_.expect(false.B))
            ftq.step()
          }
          program.foreach(i => dispatches.getOrElse(i.pc, Vector.empty).size shouldBe 1)
          finalWrites shouldBe Vector(BigInt(expectedLastValue))
          val gaps            = program
            .sliding(2)
            .collect {
              case Vector(a, b) if csrPcs(a.pc) => dispatches(b.pc).head - retirement(a.pc)
            }
            .toVector
          Measurement(completionCycle + 1, redirects, recovering, gaps)
        }

        val setup   = Vector(
          Instruction(0x1000, addi(1, 0, 53)),
          Instruction(0x1004, addi(2, 0, 0x600)),
          Instruction(0x1008, addi(3, 0, 0x400)),
        )
        run(setup, Set.empty, 0x400)
        val writes  = Vector(csrw(0x340, 1), csrw(0x341, 2), csrw(0x305, 3)).take(count)
        val program = (writes :+ addi(4, 1, 1)).zipWithIndex.map { case (bits, index) =>
          Instruction(0x100c + 4 * index, bits)
        }
        val result  = run(program, program.dropRight(1).map(_.pc).toSet, 54)
        result.redirects shouldBe (if (baseline) count else 0)
        if (!baseline) result.recovering shouldBe 0
        d.io.debug.csr.machine.mscratch.expect(53.U)
        if (count == 3) { d.io.debug.csr.machine.mepc.expect(0x600.U); d.io.debug.csr.machine.mtvec.expect(0x400.U) }
        println(
          s"CSR_REFETCH_METRIC writes=$count baseline=$baseline cycles=${result.cycles} " +
            s"redirects=${result.redirects} recovering=${result.recovering} gaps=${result.gaps.mkString(",")}"
        )
      }
    }
  }
}
