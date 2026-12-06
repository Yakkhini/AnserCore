package ansercore.backend.rob

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles.BundleParams
import ansercore.backend.issue.AnsIssueParams
import ansercore.backend.exu.AnsExecResult

/** Elaboration-time identity and capability; one accepted report is one completion task. */
final case class AnsRobWbSource(sourceId: String, shape: AnsRobWbShape, peers: Set[String]) {
  def counted: Boolean = peers.size > 1
}

final case class AnsRobWbTopology(sources: Seq[AnsRobWbSource]) {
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
  def rawPorts(p:      BundleParams)         = MixedVec(sources.map(s => Valid(new AnsRobWriteback(p, s.shape))))
  def preparedPorts(p: BundleParams)         = MixedVec(sources.map(s => Valid(new AnsRobPreparedWriteback(p, s))))
}

object AnsRobWbTopology {
  def exu(index:  Int): String = s"exu:$index"
  val uncertain: String        = "uncertain"
  def load(lane:  Int): String = s"load:$lane"
  def store(lane: Int): String = s"store:$lane"

  def generic(n: Int): AnsRobWbTopology = {
    require(n > 0, "ROB needs a completion source")
    val ids = (0 until n).map(i => s"generic:$i")
    AnsRobWbTopology(ids.map(id => AnsRobWbSource(id, AnsRobWbShape(), ids.toSet)))
  }

  /** Reviewed scalar recipe. Cross-domain/vector recipes must explicitly extend the relation. */
  lazy val backend: AnsRobWbTopology = {
    val ordinary   = AnsIssueParams.datapathExus.map { e =>
      val shape = AnsExecResult.ports(e.exuIdx) match {
        case "int"         => AnsRobWbShape.integer
        case "bju"         => AnsRobWbShape.branch
        case "fp" | "fdiv" => AnsRobWbShape.floating
        case other         => throw new IllegalArgumentException(s"unreviewed ROB completion capability $other")
      }
      exu(e.exuIdx) -> shape
    }
    val branchIds  = AnsIssueParams.datapathExus.filter(_.hasRedirect).map(e => exu(e.exuIdx)).toSet
    val arithmetic = ordinary.map(_._1).toSet -- branchIds + uncertain
    val memory     = (0 until AnsIssueParams.loadPipelineWidth).map(i => load(i) -> AnsRobWbShape.load) ++
      (0 until AnsIssueParams.lsuCompletionWidth).map(i => store(i) -> AnsRobWbShape.store)
    val memoryIds  = memory.map(_._1).toSet
    val ports      = ordinary ++ Seq(uncertain -> AnsRobWbShape.control) ++ memory
    AnsRobWbTopology(ports.map { case (id, shape) =>
      val peers = if (branchIds(id)) Set(id) else if (memoryIds(id)) memoryIds else arithmetic
      AnsRobWbSource(id, shape, peers)
    })
  }
}

/** Count is replicated on every matching report, not an independently summable local delta. */
class AnsRobPreparedWriteback(p: BundleParams, val source: AnsRobWbSource) extends AnsRobWriteback(p, source.shape) {
  val completedCountField  = Option.when(source.counted)(UInt(p.uop.wbCountWidth.W))
  def completedCount: UInt = completedCountField.getOrElse(1.U(p.uop.wbCountWidth.W))
}
