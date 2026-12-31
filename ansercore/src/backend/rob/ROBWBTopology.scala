// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.issue.IssueParams
import ansercore.backend.exu.ExecResult

/** Elaboration-time identity and capability; one accepted report is one completion task. */
final case class ROBWBSource(sourceID: String, shape: ROBWBShape, peers: Set[String]) {
  def counted: Boolean = peers.size > 1
}

final case class ROBWBTopology(sources: Seq[ROBWBSource]) {
  require(sources.nonEmpty, "ROB needs a completion source")
  private val ids                            = sources.map(_.sourceID)
  require(ids.distinct.size == ids.size, "duplicate ROB completion source")
  sources.foreach { s =>
    require(s.peers.contains(s.sourceID), "completion relation must include self")
    require(s.peers.subsetOf(ids.toSet), "unknown completion peer")
  }
  sources.foreach { a =>
    sources.foreach { b =>
      require(a.peers.contains(b.sourceID) == b.peers.contains(a.sourceID), "asymmetric completion relation")
    }
  }
  val size: Int                              = sources.size
  def index(sourceID: String): Int           = {
    val i = ids.indexOf(sourceID)
    require(i >= 0, s"unknown ROB completion source $sourceID")
    i
  }
  def peers(i:         Int): Seq[Int]        = sources.indices.filter(j => sources(i).peers.contains(ids(j)))
  def compatible(i:    Int, j: Int): Boolean = sources(i).peers.contains(ids(j))
  def rawPorts(p:      BundleParams)         = MixedVec(sources.map(s => Valid(new ROBWriteback(p, s.shape))))
  def preparedPorts(p: BundleParams)         = MixedVec(sources.map(s => Valid(new ROBPreparedWriteback(p, s))))
}

object ROBWBTopology {
  def exu(index:  Int): String = s"exu:$index"
  val Uncertain: String        = "uncertain"
  def load(lane:  Int): String = s"load:$lane"
  def store(lane: Int): String = s"store:$lane"

  def generic(n: Int): ROBWBTopology = {
    require(n > 0, "ROB needs a completion source")
    val ids = (0 until n).map(i => s"generic:$i")
    ROBWBTopology(ids.map(id => ROBWBSource(id, ROBWBShape(), ids.toSet)))
  }

  /** Reviewed scalar recipe. Cross-domain/vector recipes must explicitly extend the relation. */
  lazy val backend: ROBWBTopology = {
    val ordinary   = IssueParams.datapathEXUs.map { e =>
      val shape = ExecResult.ports(e.exuIdx) match {
        case "int"         => ROBWBShape.Integer
        case "bju"         => ROBWBShape.Branch
        case "fp" | "fdiv" => ROBWBShape.Floating
        case other         => throw new IllegalArgumentException(s"unreviewed ROB completion capability $other")
      }
      exu(e.exuIdx) -> shape
    }
    val branchIDs  = IssueParams.datapathEXUs.filter(_.hasRedirect).map(e => exu(e.exuIdx)).toSet
    val arithmetic = ordinary.map(_._1).toSet -- branchIDs + Uncertain
    val memory     = (0 until IssueParams.loadPipelineWidth).map(i => load(i) -> ROBWBShape.Load) ++
      (0 until IssueParams.lsuCompletionWidth).map(i => store(i) -> ROBWBShape.Store)
    val memoryIDs  = memory.map(_._1).toSet
    val ports      = ordinary ++ Seq(Uncertain -> ROBWBShape.Control) ++ memory
    ROBWBTopology(ports.map { case (id, shape) =>
      val peers = if (branchIDs(id)) Set(id) else if (memoryIDs(id)) memoryIDs else arithmetic
      ROBWBSource(id, shape, peers)
    })
  }
}

/** Count is replicated on every matching report, not an independently summable local delta. */
class ROBPreparedWriteback(p: BundleParams, val source: ROBWBSource) extends ROBWriteback(p, source.shape) {
  val completedCountField  = Option.when(source.counted)(UInt(p.uop.wbCountWidth.W))
  def completedCount: UInt = completedCountField.getOrElse(1.U(p.uop.wbCountWidth.W))
}
