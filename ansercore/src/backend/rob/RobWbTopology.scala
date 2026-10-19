// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.issue.IssueParams
import ansercore.backend.exu.ExecResult

/** Elaboration-time identity and capability; one accepted report is one completion task. */
final case class RobWbSource(sourceId: String, shape: RobWbShape, peers: Set[String]) {
  def counted: Boolean = peers.size > 1
}

final case class RobWbTopology(sources: Seq[RobWbSource]) {
  require(sources.nonEmpty, "ROB needs a completion source")
  private val ids                            = sources.map(_.sourceId)
  require(ids.distinct.size == ids.size, "duplicate ROB completion source")
  sources.foreach { s =>
    require(s.peers.contains(s.sourceId), "completion relation must include self")
    require(s.peers.subsetOf(ids.toSet), "unknown completion peer")
  }
  sources.foreach { a =>
    sources.foreach { b =>
      require(a.peers.contains(b.sourceId) == b.peers.contains(a.sourceId), "asymmetric completion relation")
    }
  }
  val size: Int                              = sources.size
  def index(sourceId: String): Int           = {
    val i = ids.indexOf(sourceId)
    require(i >= 0, s"unknown ROB completion source $sourceId")
    i
  }
  def peers(i:         Int): Seq[Int]        = sources.indices.filter(j => sources(i).peers.contains(ids(j)))
  def compatible(i:    Int, j: Int): Boolean = sources(i).peers.contains(ids(j))
  def rawPorts(p:      BundleParams)         = MixedVec(sources.map(s => Valid(new RobWriteback(p, s.shape))))
  def preparedPorts(p: BundleParams)         = MixedVec(sources.map(s => Valid(new RobPreparedWriteback(p, s))))
}

object RobWbTopology {
  def exu(index:  Int): String = s"exu:$index"
  val uncertain: String        = "uncertain"
  def load(lane:  Int): String = s"load:$lane"
  def store(lane: Int): String = s"store:$lane"

  def generic(n: Int): RobWbTopology = {
    require(n > 0, "ROB needs a completion source")
    val ids = (0 until n).map(i => s"generic:$i")
    RobWbTopology(ids.map(id => RobWbSource(id, RobWbShape(), ids.toSet)))
  }

  /** Reviewed scalar recipe. Cross-domain/vector recipes must explicitly extend the relation. */
  lazy val backend: RobWbTopology = {
    val ordinary   = IssueParams.datapathExus.map { e =>
      val shape = ExecResult.ports(e.exuIdx) match {
        case "int"         => RobWbShape.integer
        case "bju"         => RobWbShape.branch
        case "fp" | "fdiv" => RobWbShape.floating
        case other         => throw new IllegalArgumentException(s"unreviewed ROB completion capability $other")
      }
      exu(e.exuIdx) -> shape
    }
    val branchIds  = IssueParams.datapathExus.filter(_.hasRedirect).map(e => exu(e.exuIdx)).toSet
    val arithmetic = ordinary.map(_._1).toSet -- branchIds + uncertain
    val memory     = (0 until IssueParams.loadPipelineWidth).map(i => load(i) -> RobWbShape.load) ++
      (0 until IssueParams.lsuCompletionWidth).map(i => store(i) -> RobWbShape.store)
    val memoryIds  = memory.map(_._1).toSet
    val ports      = ordinary ++ Seq(uncertain -> RobWbShape.control) ++ memory
    RobWbTopology(ports.map { case (id, shape) =>
      val peers = if (branchIds(id)) Set(id) else if (memoryIds(id)) memoryIds else arithmetic
      RobWbSource(id, shape, peers)
    })
  }
}

/** Count is replicated on every matching report, not an independently summable local delta. */
class RobPreparedWriteback(p: BundleParams, val source: RobWbSource) extends RobWriteback(p, source.shape) {
  val completedCountField  = Option.when(source.counted)(UInt(p.uop.wbCountWidth.W))
  def completedCount: UInt = completedCountField.getOrElse(1.U(p.uop.wbCountWidth.W))
}
