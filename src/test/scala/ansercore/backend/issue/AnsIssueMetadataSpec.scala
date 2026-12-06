package ansercore.backend.issue

import chisel3._
import chisel3.util._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import ansercore.backend.Bundles._
import ansercore.backend.exu.AnsExecRequest
import IssueTestUtils.zero

/** Exercise real IQ storage, migration and dequeue before consumer projection. */
class AnsIssueMetadataHarness(iqIndex: Int, port: Int, kind: String) extends Module {
  val p      = BundleParams()
  val config = AnsIssueParams.allIQs(iqIndex).copy(numEntries = 4)
  val queue  = Module(new AnsIssueQueue(p, config))
  val io     = IO(new Bundle {
    val in   = Flipped(Decoupled(new AnsScheduleRequest(p)))
    val hold = Input(Bool())
    val frm  = Input(UInt(3.W))
    val out  = Output(Valid(new AnsExecRequest(p, kind)))
  })
  queue.io.enq(0) <> io.in
  queue.io.enq(1).valid    := false.B
  queue.io.enq(1).bits     := 0.U.asTypeOf(queue.io.enq(1).bits)
  queue.io.flush           := 0.U.asTypeOf(queue.io.flush)
  queue.io.wakeUpFromWB    := 0.U.asTypeOf(queue.io.wakeUpFromWB)
  queue.io.wakeUpFromIQ    := 0.U.asTypeOf(queue.io.wakeUpFromIQ)
  queue.io.data0Cancel     := 0.U.asTypeOf(queue.io.data0Cancel)
  queue.io.ldCancel        := 0.U.asTypeOf(queue.io.ldCancel)
  queue.io.data0Resp       := 0.U.asTypeOf(queue.io.data0Resp)
  queue.io.data1Resp       := 0.U.asTypeOf(queue.io.data1Resp)
  queue.io.wbBusyTableRead := 0.U.asTypeOf(queue.io.wbBusyTableRead)
  queue.io.memFeedback.foreach(f => f := 0.U.asTypeOf(f))
  queue.io.exuBusy.foreach(_ := Mux(io.hold, Fill(FuType.width, 1.U), 0.U))
  queue.io.deq.foreach(_.ready := true.B)
  io.out.valid             := queue.io.deq(port).valid
  io.out.bits.fromFull(queue.io.deq(port).bits.full, io.frm)
}

class AnsIssueMetadataSpec extends AnyFlatSpec with ChiselScalatestTester {
  for (
    (iq, port, kind, fu) <-
      Seq((0, 1, "csr", FuType.csr), (2, 1, "bju", FuType.jmp), (3, 0, "fp", FuType.falu), (7, 0, "sta", FuType.mou))
  ) {
    it should s"preserve $kind metadata through an IQ entry and migration" in {
      test(new AnsIssueMetadataHarness(iq, port, kind)) { d =>
        zero(d.io.in.bits); d.io.in.valid.poke(false.B)
        d.io.hold.poke(true.B); d.io.frm.poke(3.U)
        d.reset.poke(true.B); d.clock.step(); d.reset.poke(false.B)
        val in     = d.io.in.bits
        in.fuType.poke(fu.U); in.robIdx.poke(13.U); in.robUopIdx.poke(2.U)
        in.pdest.poke(45.U); in.intWen.poke((kind != "fp").B); in.fpWen.poke((kind == "fp").B)
        in.srcType.foreach(_.poke(SrcType.none.U)); in.srcState.foreach(_.poke(SourceState.ready.U))
        in.ftqPtr.value.poke(63.U); in.ftqPtr.flag.poke(true.B); in.ftqOffset.poke(7.U)
        in.lqIdx.poke(91.U); in.sqIdx.poke(37.U)
        val raw    =
          if (kind == "csr") BigInt("c001f073", 16)
          else if (kind == "bju") BigInt("8082", 16)
          else if (kind == "fp") BigInt(7 << 12)
          else BigInt(3 << 25)
        in.instr.poke(raw.U); in.imm.poke(29.U); in.immType.poke(ImmType.fli.U)
        d.io.in.valid.poke(true.B); d.io.in.ready.expect(true.B); d.clock.step()
        d.io.in.valid.poke(false.B); d.clock.step(3); d.io.hold.poke(false.B)
        var cycles = 0
        while (!d.io.out.valid.peek().litToBoolean && cycles < 6) { d.clock.step(); cycles += 1 }
        d.io.out.valid.expect(true.B); d.io.out.bits.robIdx.expect(13.U)
        d.io.out.bits.robUopIdx.expect(2.U); d.io.out.bits.pdest.get.expect(45.U)
        kind match {
          case "csr" => d.io.out.bits.raw.get.expect(raw.U)
          case "bju" =>
            d.io.out.bits.isRvc.get.expect(true.B)
            d.io.out.bits.ftqPtr.get.flag.expect(true.B); d.io.out.bits.ftqOffset.get.expect(7.U)
          case "fp"  => d.io.out.bits.rm.get.expect(3.U); d.io.out.bits.fli.get.expect(29.U)
          case _     =>
            d.io.out.bits.aqrl.get.expect(3.U); d.io.out.bits.atomic.get.expect(true.B)
            d.io.out.bits.lqIdx.get.expect(91.U); d.io.out.bits.sqIdx.get.expect(37.U)
        }
      }
    }
  }
}
