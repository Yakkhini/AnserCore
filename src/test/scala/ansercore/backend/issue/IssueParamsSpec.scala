package ansercore.backend.issue

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import ansercore.backend.Bundles._
import ansercore.backend.decode.{Decode, FpDecode, ZfaDecode}

class IssueParamsSpec extends AnyFlatSpec with Matchers {
  private val params = BundleParams()
  private val exu    = IssueParams.intExus.head
  private val iq     = IssueParams.intScheduler.iqs.head

  behavior of "Issue parameter validation"

  it should "route LSU wakeups to integer and memory queues without creating fixed-latency reservations" in {
    val loads = IssueParams.loadExus.map(_.exuIdx).toSet
    loads.size shouldBe params.loadPipelineWidth
    for (q <- IssueParams.intScheduler.iqs ++ IssueParams.memScheduler.iqs)
      loads.subsetOf(q.wakeupSourceExuIdx.toSet) shouldBe true
    for (q <- IssueParams.fpScheduler.iqs)
      (loads.intersect(q.wakeupSourceExuIdx.toSet)) shouldBe empty
    for (load <- IssueParams.loadExus) {
      load.isIQWakeUpSource shouldBe true
      load.hasIssueWakeup shouldBe false
      load.fuLatencyMap shouldBe empty
    }
  }

  it should "accept the current topology and reject duplicate FU mappings before toMap" in {
    noException should be thrownBy IssueParams.validate(params)
    val error = intercept[IllegalArgumentException] {
      exu.copy(fuConfigs = exu.fuConfigs :+ exu.fuConfigs.head.copy(latency = CertainLatency(3)))
    }
    error.getMessage should include("FU types must be unique")
  }

  it should "reject source, port, latency and encoding shapes that cannot fit the datapath" in {
    intercept[IllegalArgumentException](exu.copy(intReads = Seq(Some(ReadPort(-2)), Some(ReadPort(1)), None)))
    intercept[IllegalArgumentException](
      exu.copy(intReads = Seq(Some(ReadPort(IssueParams.nIntRd)), Some(ReadPort(1)), None)).validate(params)
    )
    intercept[IllegalArgumentException](exu.copy(intWrite = Some(WritePort(IssueParams.nIntWb))).validate(params))
    intercept[IllegalArgumentException](exu.copy(fpWrite = Some(WritePort(IssueParams.nFpWb))).validate(params))
    intercept[IllegalArgumentException] {
      exu
        .copy(fuConfigs = Seq(exu.fuConfigs.head.copy(latency = CertainLatency(params.maxLatency + 1))))
        .validate(params)
    }
    intercept[IllegalArgumentException](exu.validate(params.copy(numSrc = 4)))
    intercept[IllegalArgumentException](IssueParams.validate(params.copy(maxExuCount = IssueParams.nExu - 1)))
    intercept[IllegalArgumentException](IssueParams.validate(params.copy(loadPipelineWidth = 1)))
  }

  it should "derive FEX writeback latency maps by PRF domain" in {
    val fex0 = IssueParams.exuByIndex(IssueParams.exuIdxOf("FEX0"))
    val fex2 = IssueParams.exuByIndex(IssueParams.exuIdxOf("FEX2"))
    val mul0 = IssueParams.exuByIndex(IssueParams.exuIdxOf("MUL0"))

    fex0.intWbLatencyMap shouldBe Map(FuType.falu -> 1, FuType.fcvt -> 2)
    fex2.intWbLatencyMap shouldBe Map(FuType.falu -> 1)
    fex0.fpWbLatencyMap shouldBe Map(
      FuType.falu -> 1,
      FuType.fmac -> 3,
      FuType.fcvt -> 2,
    )
    fex0.intWbPort shouldBe 1
    fex0.intWbPriority shouldBe 2
    mul0.intWbPort shouldBe 1
    mul0.uncertainIntWbPort shouldBe 3
    mul0.intWbPriority shouldBe 1
  }

  it should "reserve the decoded writeback domain of every fixed floating point instruction on every eligible EXU" in {
    val rows = (FpDecode.decodeArray ++ ZfaDecode.decodeArray).map(_._2).collect {
      case row: Decode if Set(FuType.falu, FuType.fmac, FuType.fcvt).contains(row.fuType) => row
    }
    rows.count(r => r.fuType == FuType.falu && r.intWen) should be >= 8
    for {
      row   <- rows
      owner <- IssueParams.fpExus if owner.fuTypes.contains(row.fuType)
    } {
      withClue(s"${owner.name} fu=${row.fuType} op=${row.fuOpType}: ") {
        if (row.intWen) owner.intWbLatencyMap.get(row.fuType) shouldBe owner.fuLatencyMap.get(row.fuType)
        if (row.fpWen) owner.fpWbLatencyMap.get(row.fuType) shouldBe owner.fuLatencyMap.get(row.fuType)
      }
    }
  }

  it should "reject incomplete, extra, fixed or FP-writing members of the two uncertain groups" in {
    val owner   = IssueParams.uncertainOwner
    val grouped = owner.uncertainGroups.flatten
    grouped.distinct.size shouldBe grouped.size
    owner.uncertainGroups.size shouldBe 2
    for (fu <- grouped) {
      intercept[IllegalArgumentException](owner.copy(fuConfigs = owner.fuConfigs.filterNot(_.fuType == fu)))
      intercept[IllegalArgumentException] {
        owner.copy(fuConfigs = owner.fuConfigs.map(c => if (c.fuType == fu) c.copy(latency = CertainLatency(2)) else c))
      }
      intercept[IllegalArgumentException] {
        owner.copy(fuConfigs = owner.fuConfigs.map(c => if (c.fuType == fu) c.copy(writesFpRf = true) else c))
      }
    }
    intercept[IllegalArgumentException] {
      owner.copy(fuConfigs = owner.fuConfigs :+ FuConfig("extra", FuType.fdiv, UncertainLatency))
    }
  }

  it should "reject uncertain completion ports shared with any EXU or reserved for loads" in {
    val exus  = IssueParams.allExus
    val owner = IssueParams.uncertainOwner
    noException should be thrownBy IssueParams.validateCompletionTopology(exus)
    for (port <- Seq(0, 1, 2, 4, 5, IssueParams.nIntWb)) {
      intercept[IllegalArgumentException] {
        IssueParams.validateCompletionTopology(
          exus.map(e => if (e == owner) e.copy(uncertainIntWrite = Some(WritePort(port))) else e)
        )
      }
    }
    intercept[IllegalArgumentException] {
      IssueParams.validateCompletionTopology(
        exus.updated(0, exus.head.copy(intWrite = Some(WritePort(owner.uncertainIntWbPort))))
      )
    }
    intercept[IllegalArgumentException](IssueParams.validateCompletionTopology(exus.filterNot(_ == owner)))
    intercept[IllegalArgumentException](IssueParams.validateCompletionTopology(exus :+ owner.copy(name = "second")))
  }

  it should "reject inconsistent scheduler membership and unavailable wakeup sources" in {
    intercept[IllegalArgumentException](iq.copy(schdType = FpScheduler))
    intercept[IllegalArgumentException](SchedulerParams(FpScheduler, Seq(iq)))
    intercept[IllegalArgumentException](iq.copy(wakeupSourceExuIdx = Seq(0, 0)))
    intercept[IllegalArgumentException](iq.copy(wakeupSourceExuIdx = Seq(IssueParams.nExu)).validate(params))
    intercept[IllegalArgumentException] {
      iq.copy(wakeupSourceExuIdx = Seq(IssueParams.memExus.last.exuIdx)).validate(params)
    }
    intercept[IllegalArgumentException](iq.copy(numEntries = IssueParams.maxEntries + 1).validate(params))
  }
  it should "preserve physical ports while trimming only unused IQ sources and wakeup domains" in {
    IssueParams.allIQs.map(_.numSrc) shouldBe Seq(2, 2, 2, 3, 3, 1, 1, 1, 1)
    IssueParams.pcReadExus.map(_.exuIdx) shouldBe Seq(0, 2, 4)
    IssueParams.bjuExu.exuIdx shouldBe 5
    IssueParams.allExus.map(_.intRdPorts) shouldBe Seq(
      Seq(0, 1, -1),
      Seq(4, 5, -1),
      Seq(2, 3, -1),
      Seq(0, 1, -1),
      Seq(4, 5, -1),
      Seq(2, 3, -1),
      Seq(0, -1, -1),
      Seq(-1, -1, -1),
      Seq(-1, -1, -1),
      Seq(6, -1, -1),
      Seq(7, -1, -1),
      Seq(3, -1, -1),
      Seq(5, -1, -1),
    )
    IssueParams.allExus.map(_.intWbPort) shouldBe Seq(0, 1, 1, 2, 2, 0, 1, -1, 2, -1, -1, -1, -1)
    IssueParams.allIQs.map(_.wbWakeUpCount) shouldBe Seq(6, 6, 6, 11, 5, 6, 6, 6, 11)
    for {
      q    <- IssueParams.allIQs
      e    <- q.exus
      slot <- 0 until e.sourceCount
    } {
      if (e.intRdPorts(slot) >= 0) q.sourceReadsInt(slot) shouldBe true
      if (e.fpRdPorts(slot) >= 0) q.sourceReadsFp(slot) shouldBe true
    }
  }

}
