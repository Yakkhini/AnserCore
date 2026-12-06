package ansercore.backend
import chisel3._
import chisel3.util._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import ansercore.backend.Bundles._
import ansercore.backend.rob._
import ansercore.backend.exu._
import ansercore.backend.exu.csr._
import ansercore.backend.issue._
import ansercore.backend.dispatch._
import ansercore.mem._

class AnsBundleWidthProbe extends Module                                 {
  val io           = IO(Output(Bool())); io := true.B
  val p            = BundleParams()
  val c            = AnsRobParams.from(p, 14)
  require(new StaticInst(p).getWidth == 47)
  require(new DecodedInst(p).getWidth == 149)
  require(new DynInst(p).getWidth == 185)
  require(new AnsLsqAllocRequest(p).getWidth == 43)
  require(new AnsRobPendingBoundary(p).getWidth == 92)
  val widths       = Seq(
    "StaticInst"                -> new StaticInst(p).getWidth,
    "DecodedInst"               -> new DecodedInst(p).getWidth,
    "ROB entry"                 -> new AnsRobEntry(p).getWidth,
    "Commit info"               -> new AnsRobCommitInfo(p).getWidth,
    "Commit IO"                 -> new AnsRobCommitIO(p, c).getWidth,
    "ROB admission"             -> new AnsRobAdmission(p).getWidth,
    "ROB enq"                   -> new AnsRobEnqIO(p).getWidth,
    "Trap"                      -> new AnsTrapRequest(p).getWidth,
    "Boundary"                  -> new AnsRobBoundaryInfo(p).getWidth,
    "IQ payload"                -> new AnsIssuePayload(p).getWidth,
    "IQ entry"                  -> new AnsEntryBundle(p, AnsIssueParams.allIQs.head).getWidth,
    "Legacy ExuInput transport" -> new ExuInput(p, ExecutionUnitParams(numRegSrc = p.numSrc)).getWidth,
    "DynInst before projection" -> new DynInst(p).getWidth,
    "CSR IO"                    -> new AnsRobCsrIO(p).getWidth,
    "LSQ commit IO"             -> new AnsRobLsqIO(c).getWidth,
    "LSQ allocation output"     -> new AnsLsqEnqOut(p).getWidth,
    "Memory release"            -> new AnsMemToDispatchBundle(p).getWidth,
    "Scheduler"                 -> new AnsScheduleRequest(p).getWidth,
    "LSQ allocation"            -> new AnsLsqAllocation(p).getWidth,
    "LSU result"                -> new AnsLsuResult(p).getWidth,
    "Backend memory IO"         -> new AnsBackendMemIO(p).getWidth,
    "ROB WB incl valid"         -> AnsRobWbShape.backend.map(s => new AnsRobWriteback(p, s).getWidth + 1).sum,
  ) ++ AnsExecKind.ports.distinct.map(k => s"Request $k" -> new AnsExecRequest(p, k).getWidth) ++
    Seq("csr", "fence", "control", "div").map(k => s"Request $k" -> new AnsExecRequest(p, k).getWidth) ++
    AnsExecResult.ports.distinct.map(k => s"Result $k" -> new AnsExecResult(p, k).getWidth)
  val entryBudgets = Seq(209, 178, 179, 170, 170, 183, 183, 185, 183)
  for ((iq, budget) <- AnsIssueParams.allIQs.zip(entryBudgets)) {
    val bits = new AnsEntryBundle(p, iq).getWidth
    println(s"[bundle-width] ${iq.name} entry = $bits")
    require(bits <= budget)
  }
  val issueBudgets = Seq(155, 176, 155, 144, 155, 155, 147, 147, 147, 160, 160, 162, 160)
  for ((e, budget) <- AnsIssueParams.allExus.zip(issueBudgets)) {
    val bits = new IssueQueueIssueBundle(
      IssueQueueParams(),
      ExecutionUnitParams(numRegSrc = p.numSrc),
      p,
      e.issueTransportShape,
    ).getWidth
    println(s"[bundle-width] ${e.name} issue = $bits")
    require(bits <= budget)
  }
  widths.foreach { case (n, b) => println(s"[bundle-width] $n = $b") }
  require(AnsRobWbTopology.backend.preparedPorts(p).getWidth == 652)
  require(new AnsRobEntry(p).getWidth == 48)
  require(new AnsRobCommitEntry(p).getWidth == 38)
  require(new AnsRobEnqIO(p).getWidth == 434)
  require(new AnsEntryBundle(p, AnsIssueParams.allIQs.head).getWidth <= 209)
  require(new AnsScheduleRequest(p).getWidth <= 192)
  require(new AnsLsqEnqOut(p).getWidth == 240)
  require(new AnsExecResult(p, "control").getWidth == 100)
  require(new AnsRobCommitIO(p, c).getWidth == 154)
  require(new AnsTrapRequest(p).getWidth == 145)
  require(new AnsRobBoundaryInfo(p).getWidth == 155)
  require(new AnsIssuePayload(p).getWidth <= 67)
  require(new AnsLsqAllocation(p).getWidth == 59)
  require(new AnsLsuResult(p).getWidth == 102)
  require(AnsRobWbShape.backend.map(s => new AnsRobWriteback(p, s).getWidth + 1).sum == 613)
  for (w <- Seq(4, 6, 8)) {
    val params = p.copy(commitWidth = w)
    val config = AnsRobParams.from(params, 14)
    require(new AnsRobCommitIO(params, config).getWidth == 42 + 28 * w)
    require(new AnsBackendMemIO(params).getWidth == (if (w == 8) 1653 else 1648))
    require(new AnsRobCsrIO(params).getWidth == (if (w == 8) 246 else 245))
    require(new AnsRobLsqIO(config).getWidth == (if (w == 8) 21 else 18))
  }
}
class AnsBundleWidthsSpec extends AnyFlatSpec with ChiselScalatestTester {
  it should "enforce consumer payload budgets for 4/6/8 retirement widths" in {
    test(new AnsBundleWidthProbe)(d => d.io.expect(true.B))
  }
}
