// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Final operand selection after DataPath data1 reads PRF/RegCache into ExuInput. dataSources selects reg,
 * regcache, forward, bypass, imm or zero. forward uses the producer's combinational output; bypass uses its
 * one-cycle delayed copy. exuSources records producer exuIdx + 1. ExuInputPipe breaks the combinational
 * forwarding loop between this network and EXUs.
 */
package ansercore.backend.datapath

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.issue.IssueParams
import ansercore.backend.exu.{ExecKind, ExecRequest, ExecRouting}

class BypassNetworkIO(val params: BundleParams = BundleParams()) extends Bundle {
  val fromDataPath =
    Vec(IssueParams.nExu, Flipped(Decoupled(new ExuInput(params, ExecutionUnitParams(numRegSrc = params.numSrc)))))

  /** RegCache read data flattened by EXU and source; the port is absent when disabled. */
  val rcData =
    Option.when(params.enableRegCache)(Input(Vec(IssueParams.nExu, Vec(params.numSrc, UInt(params.xlen.W)))))

  /** Combinational EXU outputs supplying forward and bypass data. */
  val fromExu = Vec(IssueParams.nExu, Flipped(Valid(UInt(params.xlen.W))))

  val frm            = Input(UInt(3.W))
  val toExu          = MixedVec(ExecKind.ports.map(k => Decoupled(new ExecRequest(params, k))))
  val uncertainToExu = MixedVec(
    Seq(ExecKind.div, ExecKind.control).map(k => Decoupled(new ExecRequest(params, k)))
  )
}

class BypassNetwork(val params: BundleParams = BundleParams()) extends Module {
  val io = IO(new BypassNetworkIO(params))

  val nExu   = IssueParams.nExu
  val numSrc = params.numSrc

  private val forwardData  = VecInit(io.fromExu.map(_.bits))
  private val forwardValid = VecInit(io.fromExu.map(_.valid))
  private val bypass1Data  = VecInit(io.fromExu.map(x => RegEnable(x.bits, x.valid)))
  private val bypass1Valid = RegNext(forwardValid, 0.U.asTypeOf(forwardValid))

  for (e <- 0 until nExu) {
    val in       = io.fromDataPath(e)
    val selected = WireInit(in.bits)
    in.ready := ExecRouting(
      selected,
      in.valid,
      io.frm,
      IssueParams.exuByIndex(e),
      io.toExu(e),
      if (e == IssueParams.uncertainOwner.exuIdx) io.uncertainToExu.toSeq else Seq.empty,
    )

    for (s <- 0 until numSrc) {
      val dataSource = in.bits.dataSources(s)
      val exu        = IssueParams.exuByIndex(e)
      val owner      = IssueParams.allIQs.find(_.exus.contains(exu)).get
      val producers  =
        if (s < exu.sourceCount) owner.wakeupSourceExuIdx.filter(owner.sourceCanWakeFrom(s, _)) else Seq.empty
      val producerOH = VecInit((0 until nExu).map { p =>
        if (producers.contains(p)) in.bits.exuSources(s) === (p + 1).U else false.B
      })

      def selectSource(data: Vec[UInt], valid: Vec[Bool]): UInt =
        Mux1H(producerOH, (0 until nExu).map(p => Mux(valid(p), data(p), 0.U(params.xlen.W))))

      when(in.fire && DataSource.readForward(dataSource)) {
        assert((producerOH.asUInt & forwardValid.asUInt).orR, "forward source must be valid")
      }
      when(in.fire && DataSource.readBypass(dataSource)) {
        assert((producerOH.asUInt & bypass1Valid.asUInt).orR, "bypass source must be valid")
      }
      if (!params.enableRegCache) {
        when(in.fire) {
          assert(!DataSource.readRegCache(dataSource), "RegCache source selected while RegCache is disabled")
        }
      }
      val forward = selectSource(forwardData, forwardValid)
      val bypass1 = selectSource(bypass1Data, bypass1Valid)
      val imm     = ImmPacking.extend(in.bits.imm, in.bits.immType, params.xlen)

      val sourceCases = Seq(
        DataSource.readRegOH(dataSource)   -> in.bits.src(s),
        DataSource.readForward(dataSource) -> forward,
        DataSource.readBypass(dataSource)  -> bypass1,
        DataSource.readImm(dataSource)     -> imm,
        DataSource.readZero(dataSource)    -> 0.U(params.xlen.W),
      ) ++ (if (params.enableRegCache) Seq(DataSource.readRegCache(dataSource) -> io.rcData.get(e)(s)) else Seq.empty)
      selected.src(s) := Mux1H(sourceCases)
    }
    when(in.bits.fuType === FuType.alu.U && in.bits.instr(6, 0) === "b0010111".U) {
      selected.src(0) := in.bits.pc
      selected.src(1) := ImmPacking.extend(in.bits.imm, ImmType.u.U, params.xlen)
    }
  }
}
