// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* ROB compression unit. Instead of Kunminghu's recursive 2^RenameWidth DecodeLogic table, scan canCompress
 * combinationally without a Rocket dependency. Scalar operation excludes x86 uopIdx and multi-uop splitting.
 * isLastInFtqEntry prevents compression across FTQ entries.
 */
package ansercore.backend.rename

import ansercore.backend.RetireGroupingPolicy
import chisel3._
import chisel3.util._

import ansercore.backend.Bundles.{BundleParams, DecodedInst, FuType}

class CompressOut(val params: BundleParams) extends Bundle {
  val needRobFlags   = Vec(params.renameWidth, Output(Bool()))
  val instrSizes     = Vec(params.renameWidth, Output(UInt(RenameParams.instrSizeWidth.W)))
  val masks          = Vec(params.renameWidth, Output(UInt(params.renameWidth.W)))
  val canCompressVec = Vec(params.renameWidth, Output(Bool()))
}

class CompressUnitIO(val params: BundleParams) extends Bundle {
  val in  = Vec(params.renameWidth, Flipped(Valid(new DecodedInst(params))))
  val out = new CompressOut(params)
}

class CompressUnit(val params: BundleParams = BundleParams()) extends Module {
  val width = params.renameWidth

  val io = IO(new CompressUnitIO(params))

  // An instruction is compressible when valid, exception-free and marked compressible by Decode.
  val canCompress = io.in.map { in =>
    in.valid && in.bits.canRobCompress && RetireGroupingPolicy.safe(in.bits)
  }
  val linked      = (0 until width - 1).map { lane =>
    canCompress(lane) && canCompress(lane + 1) && RetireGroupingPolicy.adjacent(
      io.in(lane).bits,
      io.in(lane + 1).bits,
    )
  }

  for (i <- 0 until width) {
    // Find all lanes in the same contiguous compressible run as lane i; links must permit compression without crossing an FTQ entry.
    val sameRun      = (0 until width).map { j =>
      val lo = math.min(i, j)
      val hi = math.max(i, j)
      canCompress(i) && (lo until hi).map(linked(_)).foldLeft(true.B)(_ && _)
    }
    val runMask      = VecInit(sameRun).asUInt
    val selfMask     = VecInit((0 until width).map(j => j.U === i.U)).asUInt
    val nextCompress = if (i == width - 1) false.B else linked(i)

    // A noncompressible lane forms a singleton group with size one.
    io.out.canCompressVec(i) := canCompress(i)
    io.out.masks(i)          := Mux(canCompress(i), runMask, selfMask)
    io.out.instrSizes(i)     := Mux(canCompress(i), PopCount(runMask), 1.U)
    // Only the final lane of each compressible run allocates a ROB entry; every noncompressible lane also allocates one.
    io.out.needRobFlags(i)   := Mux(canCompress(i), !nextCompress, true.B)
  }
}
