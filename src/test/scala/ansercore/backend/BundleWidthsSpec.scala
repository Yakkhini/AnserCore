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

class BundleWidthProbe extends Module                                 {
  val io           = IO(Output(Bool())); io := true.B
  val p            = BundleParams()
  val c            = RobParams.from(p, 14)
  require(new StaticInst(p).getWidth == 47)
  require(new DecodedInst(p).getWidth == 149)
  require(new DynInst(p).getWidth == 185)
  require(new LsqAllocRequest(p).getWidth == 43)
  require(new RobPendingBoundary(p).getWidth == 92)
  val widths       = Seq(
    "StaticInst"                -> new StaticInst(p).getWidth,
    "DecodedInst"               -> new DecodedInst(p).getWidth,
    "ROB entry"                 -> new RobEntry(p).getWidth,
    "Commit info"               -> new RobCommitInfo(p).getWidth,
    "Commit IO"                 -> new RobCommitIO(p, c).getWidth,
    "ROB admission"             -> new RobAdmission(p).getWidth,
    "ROB enq"                   -> new RobEnqIO(p).getWidth,
    "Trap"                      -> new TrapRequest(p).getWidth,
    "Boundary"                  -> new RobBoundaryInfo(p).getWidth,
    "IQ payload"                -> new IssuePayload(p).getWidth,
    "IQ entry"                  -> new EntryBundle(p, IssueParams.allIQs.head).getWidth,
    "Legacy ExuInput transport" -> new ExuInput(p, ExecutionUnitParams(numRegSrc = p.numSrc)).getWidth,
    "DynInst before projection" -> new DynInst(p).getWidth,
    "CSR IO"                    -> new RobCsrIO(p).getWidth,
    "LSQ commit IO"             -> new RobLsqIO(c).getWidth,
    "LSQ allocation output"     -> new LsqEnqOut(p).getWidth,
    "Memory release"            -> new MemToDispatchBundle(p).getWidth,
    "Scheduler"                 -> new ScheduleRequest(p).getWidth,
    "LSQ allocation"            -> new LsqAllocation(p).getWidth,
    "LSU result"                -> new AnsLsuResult(p).getWidth,
    "Backend memory IO"         -> new BackendMemIO(p).getWidth,
    "ROB WB incl valid"         -> RobWbShape.backend.map(s => new RobWriteback(p, s).getWidth + 1).sum,
  ) ++ ExecKind.ports.distinct.map(k => s"Request $k" -> new ExecRequest(p, k).getWidth) ++
    Seq("csr", "fence", "control", "div").map(k => s"Request $k" -> new ExecRequest(p, k).getWidth) ++
    ExecResult.ports.distinct.map(k => s"Result $k" -> new ExecResult(p, k).getWidth)
  val entryBudgets = Seq(163, 132, 133, 148, 148, 113, 113, 115, 113)
  for ((iq, budget) <- IssueParams.allIQs.zip(entryBudgets)) {
    val bits = new EntryBundle(p, iq).getWidth
    println(s"[bundle-width] ${iq.name} entry = $bits")
    require(bits <= budget)
  }
  val issueBudgets = Seq(155, 176, 155, 144, 155, 155, 147, 147, 147, 160, 160, 162, 160)
  for ((e, budget) <- IssueParams.allExus.zip(issueBudgets)) {
    val bits = new IssueQueueIssueBundle(
      Bundles.IssueQueueParams(),
      ExecutionUnitParams(numRegSrc = p.numSrc),
      p,
      e.issueTransportShape,
    ).getWidth
    println(s"[bundle-width] ${e.name} issue = $bits")
    require(bits <= budget)
  }
  widths.foreach { case (n, b) => println(s"[bundle-width] $n = $b") }
  require(RobWbTopology.backend.preparedPorts(p).getWidth == 652)
  require(new RobEntry(p).getWidth == 48)
  require(new RobCommitEntry(p).getWidth == 38)
  require(new RobEnqIO(p).getWidth == 434)
  require(new EntryBundle(p, IssueParams.allIQs.head).getWidth <= 163)
  require(new ScheduleRequest(p).getWidth <= 192)
  require(new LsqEnqOut(p).getWidth == 240)
  require(new ExecResult(p, "control").getWidth == 100)
  require(new RobCommitIO(p, c).getWidth == 154)
  require(new TrapRequest(p).getWidth == 145)
  require(new RobBoundaryInfo(p).getWidth == 155)
  require(new IssuePayload(p).getWidth <= 67)
  require(new LsqAllocation(p).getWidth == 59)
  require(new AnsLsuResult(p).getWidth == 102)
  require(RobWbShape.backend.map(s => new RobWriteback(p, s).getWidth + 1).sum == 613)
  for (w <- Seq(4, 6, 8)) {
    val params = p.copy(commitWidth = w)
    val config = RobParams.from(params, 14)
    require(new RobCommitIO(params, config).getWidth == 42 + 28 * w)
    require(new BackendMemIO(params).getWidth == (if (w == 8) 1653 else 1648))
    require(new RobCsrIO(params).getWidth == (if (w == 8) 246 else 245))
    require(new RobLsqIO(config).getWidth == (if (w == 8) 21 else 18))
  }
}
class BundleWidthsSpec extends AnyFlatSpec with ChiselScalatestTester {
  it should "enforce consumer payload budgets for 4/6/8 retirement widths" in {
    test(new BundleWidthProbe)(d => d.io.expect(true.B))
  }
}
