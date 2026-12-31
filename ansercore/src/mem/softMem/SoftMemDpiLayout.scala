// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem.softMem

import ansercore.backend.Bundles._
import ansercore.backend.dispatch.DispatchParams
import ansercore.backend.issue.{IssueParams, Load, StoreAddress, StoreData}
import ansercore.backend.rob.ROBParams
import ansercore.mem.MemFeedbackAction
import chisel3._
import chisel3.util.{log2Ceil, Cat}
import java.nio.charset.StandardCharsets
import java.util.zip.CRC32

/** Generate the ABI header for any top that embeds this memory model. */
object SoftMemDpiLayout {
  def header(params: BundleParams): String = new SoftMemDpiLayout(params).header
}

/** Field offsets are in bits, starting with the low bit of svBitVecVal[0]. */
final private[softMem] class SoftMemDpiLayout(p: BundleParams) {
  require(p.xlen == 64 && p.queueIndexWidth <= 8)
  val roles       = IssueParams.memEXUs.map(_.memRole.get)
  val loads       = roles.count(_ == Load)
  val sta         = roles.count(_ == StoreAddress)
  val stdPorts    = roles.count(_ == StoreData)
  val completions = IssueParams.lsuCompletionWidth
  require(loads == p.loadPipelineWidth && sta > 0 && stdPorts > 0)
  require(roles == Seq.fill(loads)(Load) ++ Seq.fill(sta)(StoreAddress) ++ Seq.fill(stdPorts)(StoreData))
  require(IssueParams.memFeedbackEXUs == IssueParams.memEXUs.take(loads + sta))

  final class Group(val name: String, val lanes: Int, val fields: Seq[(String, Int)]) {
    val stride = fields.map(_._2).sum
    val bits   = stride * lanes
    require(fields.map(_._1).distinct.size == fields.size)
    require(fields.forall { case (_, w) => w > 0 && w <= 64 })

    def header(base: Int): String = {
      val offsets = fields.map(_._2).scanLeft(base)(_ + _)
      val body    = fields.zip(offsets).map { case ((field, w), start) =>
        s"  Field $field{$start, $w, $stride};"
      }
      (Seq(s"inline constexpr struct ${name.capitalize}Fields {", s"  static constexpr unsigned size = $lanes;") ++
        body ++ Seq(s"} $name{};")).mkString("\n")
    }

    def pack(i: Int, values: (String, Data)*): UInt = {
      require(i < lanes && values.map(_._1) == fields.map(_._1), s"wrong $name fields")
      Cat(
        values
          .zip(fields)
          .map { case ((n, d), (_, width)) =>
            require(d.getWidth <= width, s"oversized $name.$n")
            d.asUInt.pad(width)
          }
          .reverse
      )
    }
  }
  private val rb = p.robIndexWidth
  private val pr    = p.physicalRegWidth
  private val id    = Seq("rob" -> rb, "uop" -> p.uop.uopIndexWidth)
  private val key   = id ++ Seq("lq" -> p.queueIndexWidth, "sq" -> p.queueIndexWidth)
  private val valid = Seq("valid" -> 1)
  private val meta  =
    key ++ Seq("owns" -> 2, "op" -> FUOpType.Width, "pdest" -> pr, "intWen" -> 1, "fpWen" -> 1, "aqrl" -> 2)
  private val count = ROBParams.from(p).commitCountWidth
  private val fault = Seq("fault" -> p.exceptionBits, "value" -> p.xlen, "mmio" -> 1)
  val retire        = new Group("retire", 1, Seq("head" -> rb, "count" -> count, "loads" -> count, "stores" -> count))
  val redirect      = new Group("redirect", 1, valid ++ Seq("rob" -> rb, "itself" -> 1))
  val alloc         = new Group("alloc", p.renameWidth, valid ++ meta)
  val request       = new Group("request", roles.size, valid ++ meta ++ Seq("operand" -> p.xlen, "disp" -> 12))
  val grant         = new Group("grant", 1, valid ++ id)
  val maintenance   = new Group("maintenance", 1, valid ++ id ++ Seq("op" -> FUOpType.Width, "taken" -> 1))
  val inputs        = Seq(retire, redirect, alloc, request, grant, maintenance)
  val ready         = new Group("ready", roles.size, valid)
  val feedback      =
    new Group("feedback", (loads + sta) * 2, valid ++ key ++ Seq("action" -> MemFeedbackAction.getWidth))
  val wakeup        = new Group("wakeup", loads, valid ++ id ++ Seq("pdest" -> pr))
  val cancel        = new Group("cancel", loads, valid ++ id)
  val result        =
    new Group("result", loads, valid ++ id ++ fault ++ Seq("pdest" -> pr, "intWen" -> 1, "fpWen" -> 1, "replay" -> 1))
  val completion    =
    new Group("completion", completions, valid ++ id ++ fault ++ Seq("half" -> p.uop.completionIndexWidth))
  val release       = new Group(
    "release",
    1,
    Seq("loads" -> log2Ceil(DispatchParams.LQEntries + 1), "stores" -> log2Ceil(DispatchParams.SQEntries + 1)),
  )
  val permission    = new Group("permission", 1, valid ++ id)
  val done          = new Group("done", 1, valid ++ id ++ Seq("mmioBusy" -> 1))
  val response      = new Group("response", 1, valid ++ id ++ Seq("ready" -> 1))
  val outputs       = Seq(ready, feedback, wakeup, cancel, result, completion, release, permission, done, response)
  val inBits        = inputs.map(_.bits).sum
  val outBits       = outputs.map(_.bits).sum

  def read(bits: UInt, group: Group, lane: Int = 0)(field: String): UInt = {
    require(outputs.contains(group) && lane < group.lanes)
    val offset = outputs.takeWhile(_ != group).map(_.bits).sum + group.stride * lane +
      group.fields.takeWhile(_._1 != field).map(_._2).sum
    val width  = group.fields.toMap.apply(field)
    bits(offset + width - 1, offset)
  }

  private def definitions(groups: Seq[Group]) =
    groups.zip(groups.map(_.bits).scanLeft(0)(_ + _)).map { case (g, start) => g.header(start) }.mkString("\n")

  private val codes = {
    import LSUOpType._
    Seq(
      "Lb"        -> lb,
      "Lbu"       -> lbu,
      "Lh"        -> lh,
      "Lhu"       -> lhu,
      "Lw"        -> lw,
      "Lwu"       -> lwu,
      "Ld"        -> ld,
      "Flw"       -> flw,
      "Fld"       -> fld,
      "PrefetchI" -> prefetchI,
      "PrefetchR" -> prefetchR,
      "PrefetchW" -> prefetchW,
      "Sb"        -> sb,
      "Sh"        -> sh,
      "Sw"        -> sw,
      "Sd"        -> sd,
      "Fsw"       -> fsw,
      "Fsd"       -> fsd,
      "CboZero"   -> cboZero,
      "CboClean"  -> cboClean,
      "CboFlush"  -> cboFlush,
      "CboInval"  -> cboInval,
      "LrW"       -> lrW,
      "ScW"       -> scW,
      "SwapW"     -> amoswapW,
      "AddW"      -> amoaddW,
      "XorW"      -> amoxorW,
      "AndW"      -> amoandW,
      "OrW"       -> amoorW,
      "MinW"      -> amominW,
      "MaxW"      -> amomaxW,
      "MinuW"     -> amominuW,
      "MaxuW"     -> amomaxuW,
      "LrD"       -> lrD,
      "ScD"       -> scD,
      "SwapD"     -> amoswapD,
      "AddD"      -> amoaddD,
      "XorD"      -> amoxorD,
      "AndD"      -> amoandD,
      "OrD"       -> amoorD,
      "MinD"      -> amominD,
      "MaxD"      -> amomaxD,
      "MinuD"     -> amominuD,
      "MaxuD"     -> amomaxuD,
    )
      .map { case (name, code) =>
        val cppName = name.replaceAll("([a-z])([A-Z])", "$1_$2").toUpperCase(java.util.Locale.ROOT)
        s"  {Op::$cppName, ${code.litValue}},"
      }
      .mkString("\n")
  }

  private val body   =
    s"""#pragma once
       |#include "softmem/isa.hpp"
       |namespace softmem::abi {
       |struct Field {
       |  unsigned start, width, stride;
       |  constexpr Field operator()(unsigned lane) const {
       |    return {start + lane * stride, width, stride};
       |  }
       |};
       |inline constexpr unsigned version = 1;
       |inline constexpr unsigned inputBits = $inBits, outputBits = $outBits;
       |inline constexpr unsigned loads = $loads, sta = $sta, stdPorts = $stdPorts;
       |inline constexpr unsigned robEntries = ${ROBParams.from(p).robSize};
       |inline constexpr unsigned lqEntries = ${DispatchParams.LQEntries}, sqEntries = ${DispatchParams.SQEntries};
       |inline constexpr unsigned commitWidth = ${p.commitWidth};
       |inline constexpr unsigned retryIq = ${MemFeedbackAction.retryIq.litValue};
       |inline constexpr unsigned releaseIq = ${MemFeedbackAction.releaseIq.litValue};
       |inline constexpr unsigned fence = ${FenceOpType.fence.litValue}, fenceI = ${FenceOpType.fenceI.litValue};
       |inline constexpr unsigned sfence = ${FenceOpType.sfenceVMA.litValue}, pauseHint = ${FenceOpType.pause.litValue};
       |inline constexpr unsigned loadMisaligned = ${ExceptionBits.LoadMisaligned}, loadAccess = ${ExceptionBits.LoadAccessFault}, loadPage = ${ExceptionBits.LoadPageFault};
       |inline constexpr unsigned storeMisaligned = ${ExceptionBits.StoreMisaligned}, storeAccess = ${ExceptionBits.StoreAccessFault}, storePage = ${ExceptionBits.StorePageFault};
       |struct Code { Op op; unsigned encoding; };
       |inline constexpr Code codes[] = {
       |$codes
       |};
       |${definitions(inputs)}
       |${definitions(outputs)}
       |""".stripMargin
  val checksum: Long = {
    val crc = new CRC32
    crc.update(body.getBytes(StandardCharsets.UTF_8))
    crc.getValue
  }
  val header: String = body + s"inline constexpr unsigned checksum = ${checksum}u;\n} // namespace softmem::abi\n"
}
