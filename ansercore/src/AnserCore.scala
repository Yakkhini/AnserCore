/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package ansercore

import ansercore.backend.{Backend, BackendDebugIO, BackendMemIO, BackendParameters, BackendRecoveryProbe}
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.exu.{ExuDpiCatalog, ExuModel}
import ansercore.backend.exu.csr.{CsrMmuContext, CsrPlatformIO}
import ansercore.frontend.Frontend
import ansercore.frontend.ifu.icache.ICacheL2IO
import ansercore.mem.MemModel
import ansercore.mem.softMem.SoftMemDpiLayout
import chisel3._
import chisel3.util.{Cat, RegEnable}
import circt.stage.ChiselStage
import java.nio.file.{Files, Path, Paths}
import _root_.probe.ProbeModule

/** Core composition. Backend and the selected memory block are siblings; the system supplies instruction services. */
class AnserCore(
  val params:         BundleParams = BundleParams(),
  val exuModel:       ExuModel     = ExuModel.Stub,
  val memModel:       MemModel     = MemModel.SoftMemDpi(),
  val enableSimProbe: Boolean      = false,
  val enableSoftMmu:  Boolean      = false,
  val enableMonitor:  Boolean      = false,
) extends Module {
  val io       = IO(new Bundle {
    val resetVector = Input(UInt(BackendParameters.pcWidth.W))
    val mmu         = new FrontendMMUIO
    val l2          = new ICacheL2IO
    val platform    = Input(new CsrPlatformIO)
    val mem         = Option.when(memModel.external)(new BackendMemIO(params))
    val debug       = Output(new BackendDebugIO(params))
    val simProbe    = Option.when(enableSimProbe)(Output(new BackendRecoveryProbe(params)))
    val mmuContext  = Option.when(enableSoftMmu)(Output(new CsrMmuContext))
  })
  val frontend = Module(new Frontend)
  val backend  = Module(
    new Backend(
      params,
      exuModel       = exuModel,
      enableSimProbe = enableSimProbe,
      enableSoftMmu  = enableSoftMmu,
      enableMonitor  = enableMonitor,
    )
  )
  val memBlock = memModel.instantiate(params)
  backend.io.frontend     <> frontend.io.backend
  frontend.io.resetVector := io.resetVector
  io.mmu                  <> frontend.io.mmu
  io.l2                   <> frontend.io.l2
  backend.io.platform     := io.platform
  memBlock.foreach(_.io.mem <> backend.io.mem)
  io.mem.foreach(_ <> backend.io.mem)
  io.debug                := backend.io.debug
  io.simProbe.zip(backend.io.simProbe).foreach { case (sink, source) => sink := source }
  io.mmuContext.zip(backend.io.mmuContext).foreach { case (sink, source) => sink := source }
}

/** Shared Verilator platform for AM, Linux and directed programs. */
class SimTop(p: BundleParams = BundleParams(), monitor: Boolean = true) extends Module {
  val mtip       = IO(Input(Bool()))
  val msip       = IO(Input(Bool()))
  val meip       = IO(Input(Bool()))
  val seip       = IO(Input(Bool()))
  val mtime      = IO(Input(UInt(64.W)))
  val mtimeValid = IO(Input(Bool()))

  val core = Module(
    new AnserCore(
      p,
      exuModel      = ExuModel.Dpi(),
      memModel      = MemModel.SoftMemDpi(),
      enableMonitor = monitor,
      enableSoftMmu = true,
    )
  )
  core.io.platform := 0.U.asTypeOf(core.io.platform)
  core.io.platform.mtip       := mtip
  core.io.platform.msip       := msip
  core.io.platform.meip       := meip
  core.io.platform.seip       := seip
  core.io.platform.time.valid := mtimeValid
  core.io.platform.time.bits  := mtime

  val resetVector         = IO(Input(UInt(BackendParameters.pcWidth.W)))
  val ramBase             = IO(Input(UInt(64.W)))
  val ramSize             = IO(Input(UInt(64.W)))
  val l2                  = IO(new ICacheL2IO)
  val externalItlb        = IO(Input(Bool()))
  val itlbReqValid        = IO(Output(Bool()))
  val itlbReqVpn          = IO(Output(UInt(core.io.mmu.itlb.req.bits.vpn.getWidth.W)))
  val itlbRespPpn         = IO(Input(UInt(core.io.mmu.itlb.resp.ppn.getWidth.W)))
  val itlbRespPageFault   = IO(Input(Bool()))
  val itlbRespAccessFault = IO(Input(Bool()))
  val mmuSatp             = IO(Output(UInt(64.W)))
  val mmuPrivilege        = IO(Output(UInt(2.W)))
  val mmuMstatus          = IO(Output(UInt(64.W)))
  val mmuPmpConfig        = IO(Output(UInt(128.W)))
  val mmuPmpAddress       = IO(Output(UInt(1024.W)))
  require(l2.resp.bits.data.getWidth == 256)
  core.io.resetVector := resetVector
  l2                  <> core.io.l2
  val mmu = core.io.mmu
  mmu.itlb.resp := 0.U.asTypeOf(mmu.itlb.resp)
  val identityPpn = RegEnable(mmu.itlb.req.bits.vpn, mmu.itlb.req.valid)
  mmu.itlb.resp.hit         := true.B
  mmu.itlb.resp.ppn         := Mux(externalItlb, itlbRespPpn, identityPpn)
  mmu.itlb.resp.pageFault   := externalItlb && itlbRespPageFault
  mmu.itlb.resp.accessFault := externalItlb && itlbRespAccessFault
  itlbReqValid              := mmu.itlb.req.valid
  itlbReqVpn                := mmu.itlb.req.bits.vpn
  val context = core.io.mmuContext.get
  mmuSatp                 := context.satp
  mmuPrivilege            := context.privilege
  mmuMstatus              := context.mstatus
  mmuPmpConfig            := Cat(context.pmpConfig.reverse)
  mmuPmpAddress           := Cat(context.pmpAddress.reverse)
  private def allowed(pa: UInt): Bool = pa >= ramBase && (pa - ramBase) < ramSize
  mmu.pmp.resp.allowFetch := allowed(mmu.pmp.pAddr)
  mmu.pmp.resp.allowLoad  := true.B
  mmu.pmp.resp.allowStore := true.B
  mmu.pma.resp.allowFetch := allowed(mmu.pma.pAddr)
  mmu.pma.resp.allowLoad  := true.B
  mmu.pma.resp.allowStore := true.B
  mmu.pma.resp.cacheable  := true.B
  mmu.pma.resp.memory     := true.B
}

object Main {
  private def emitCore(target: String, options: List[String]): Unit = {
    val (memoryOptions, executionOptions) = options.partition(_.startsWith("--mem="))
    require(memoryOptions.length <= 1, "specify --mem only once")
    val memory                            =
      memoryOptions.headOption.map(x => MemModel.parse(x.stripPrefix("--mem="))).getOrElse(MemModel.SoftMemDpi())
    ChiselStage.emitSystemVerilogFile(
      new AnserCore(exuModel = ExuModel.parse(executionOptions), memModel = memory),
      Array("--target-dir", target),
    )
  }

  private def emitSimulation(target: Path)(top: BundleParams => RawModule): Unit = {
    val params = BundleParams()
    Files.createDirectories(target)
    Files.writeString(target.resolve("softmem_layout.hpp"), SoftMemDpiLayout.header(params))
    ProbeModule.reset()
    ChiselStage.emitSystemVerilogFile(top(params), Array("--target-dir", target.toString))
    ProbeModule.collect("dut", target.toString)
  }

  private def emitSimTop(target: Path, options: List[String] = Nil): Unit = {
    require(options.forall(Set("--no-monitor", "--external-exu-catalog")), "unexpected simulation option")
    emitSimulation(target)(p => new SimTop(p, monitor = !options.contains("--no-monitor")))
    // Standalone CMake tests share a separate catalog with the EXU DPI tests.
    if (!options.contains("--external-exu-catalog")) ExuDpiCatalog.write(target)
  }

  private def emitSta(target: String): Unit =
    ChiselStage.emitSystemVerilogFile(
      gen         = new AnserCore(memModel = MemModel.ExternalTest),
      args        = Array("--target-dir", target),
      firtoolOpts = Array(
        "--lowering-options=disallowLocalVariables,disallowExpressionInliningInPorts,disallowPackedArrays",
        "-disable-layers=Verification",
      ),
    )

  def main(args: Array[String]): Unit = args.toList match {
    // --soft-backend selects additional C++ sources. Both builds use SimTop.
    case Nil | List("--soft-backend")                        =>
      emitSimTop(Paths.get("out/verilog"))
      emitSta("out/sta")
    case List("--core")                                      => emitCore("out/frontend-backend", Nil)
    case "--core" :: dir :: opts if !dir.startsWith("--")    => emitCore(dir, opts)
    case "--sim" :: dir :: opts if !dir.startsWith("--")     => emitSimTop(Paths.get(dir), opts)
    case List("--backend-sim", dir) if !dir.startsWith("--") =>
      emitSimulation(Paths.get(dir))(p => new BackendSimTop(p))
    case List("--sta", dir) if !dir.startsWith("--")         => emitSta(dir)
    case _                                                   =>
      throw new IllegalArgumentException("expected --core, --sim, --backend-sim or --sta with an output directory")
  }
}

/** Keep the sv-frontend-backend recipe and its existing arguments working. */
object FrontendBackendMain {
  def main(args: Array[String]): Unit = Main.main(Array("--core") ++ args)
}
