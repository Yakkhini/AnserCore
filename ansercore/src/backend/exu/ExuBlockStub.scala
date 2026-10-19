// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

/** The bring-up adder used by protocol tests. The timing and redirect logic live in ExuBlock. */
class ExuBlockStub(params: BundleParams = BundleParams(), externalControl: Boolean = false)
    extends ExuBlock(params, ExuModel.Stub, externalControl)

object ExuBlockStub {
  private[exu] def compute(uop: ExuInput): FuValue = {
    val params     = uop.params
    val sequential = uop.pc + uop.nextPcOffset
    val offset     = ImmPacking.extend(uop.imm, uop.immType, params.xlen)
    val jump       = uop.fuType === FuType.jmp.U
    val branch     = uop.fuType === FuType.brh.U
    val comparison = MuxLookup(BRUOpType.cmpType(uop.fuOpType), uop.src(0) === uop.src(1))(
      Seq(2.U -> (uop.src(0).asSInt < uop.src(1).asSInt), 4.U -> (uop.src(0) < uop.src(1)))
    )
    val taken      = comparison ^ BRUOpType.isInvert(uop.fuOpType)
    val jumpTarget =
      Mux(uop.fuOpType === JumpOpType.jalr, (uop.src(0) + offset) & (~1.U(params.pcWidth.W)), uop.pc + offset)
    // AUIPC's PC and extended immediate are already selected by BypassNetwork.
    val data       = Mux(jump || branch, sequential, uop.src(0) + uop.src(1))
    FuValue(data, jump || taken, Mux(jump, jumpTarget, uop.pc + offset), 0.U(5.W))
  }
}
