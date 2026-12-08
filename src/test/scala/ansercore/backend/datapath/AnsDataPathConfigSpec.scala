package ansercore.backend.datapath

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueTestUtils.zero

/** Cycle-level protocol checks, independent of EXU arithmetic implementations. */
class AnsDataPathConfigSpec extends AnyFlatSpec with ChiselScalatestTester {
  for {
    cache <- Seq(false, true)
    retry <- Seq(false, true)
  } {
    it should s"recover an expired operand hint through PRF arbitration (cache=$cache retry=$retry)" in {
      val p = BundleParams(enableRegCache = cache, enableReadRetryPriority = retry)
      test(new AnsDataPath(p)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
        zero(d.io.flush); zero(d.io.ldCancel); zero(d.io.intWriteBack); zero(d.io.fpWriteBack)
        zero(d.io.wbBusyTableWrite); d.io.rcAlloc.foreach(zero)
        d.io.pcRead.foreach(_.pc.poke(0.U))
        d.io.bjuPcRead.pc.poke(0.U); d.io.bjuPcRead.predictedTaken.poke(false.B); d.io.bjuPcRead.predictedNext.poke(0.U)
        d.io.fromIQ.foreach { i => i.valid.poke(false.B); zero(i.bits) }
        d.io.toBypassNetwork.foreach(_.ready.poke(true.B))
        def fill(base: Int): Unit                                 = {
          for (i <- 0 until 6) {
            d.io.intWriteBack(i).wen.poke(true.B)
            d.io.intWriteBack(i).addr.poke((base + i).U)
            d.io.intWriteBack(i).data.poke(((base + i) * 100).U)
          }
          d.clock.step(); zero(d.io.intWriteBack)
        }
        fill(1)
        def request(e: Int, reg: Int, fu: Int, source: Int): Unit = {
          val i = d.io.fromIQ(e)
          i.valid.poke(true.B); i.bits.common.fuType.poke(fu.U)
          i.bits.common.robIdx.poke((e + 10).U)
          i.bits.srcType(0).poke(SrcType.integer.U); i.bits.psrc(0).poke(reg.U)
          i.bits.common.dataSources(0).poke(source.U)
          i.bits.regCacheIdx.foreach(_(0).poke(0.U))
        }
        request(0, 2, FuType.alu, DataSource.registerFile)
        request(3, 1, FuType.mul, if (cache) DataSource.regCache else DataSource.registerFile)
        d.io.toIq.data0Resp(3).valid.expect((!cache).B)
        d.clock.step()
        if (cache) {
          d.io.rcData.get(3)(0).expect(100.U)
          d.io.toBypassNetwork(3).bits.dataSources(0).expect(DataSource.regCache.U)
        }
        d.io.fromIQ.foreach(_.valid.poke(false.B)); d.clock.step()
        // Keep physical register 1 intact while wrapping the small cache's slot allocator.
        fill(7); fill(13)
        request(0, 2, FuType.alu, DataSource.registerFile)
        request(3, 1, FuType.mul, if (cache) DataSource.regCache else DataSource.registerFile)
        // Change identity so the earlier attempt does not contribute to the retry budget.
        d.io.fromIQ(3).bits.common.robIdx.poke(30.U)
        for (_ <- 0 until 7) {
          d.io.toIq.data0Resp(3).valid.expect(true.B)
          d.clock.step()
        }
        d.io.toIq.data0Resp(3).valid.expect((!retry).B)
        if (!retry) d.io.fromIQ(0).valid.poke(false.B)
        d.clock.step()
        d.io.toBypassNetwork(3).valid.expect(true.B)
        d.io.toBypassNetwork(3).bits.dataSources(0).expect(DataSource.registerFile.U)
        d.io.toBypassNetwork(3).bits.src(0).expect(100.U)
        d.io.fromIQ.foreach(_.valid.poke(false.B)); d.clock.step()
      }
    }
  }
}
