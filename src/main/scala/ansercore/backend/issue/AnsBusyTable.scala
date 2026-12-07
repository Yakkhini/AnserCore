/* Fixed-latency FU/writeback busy tables. Entry k records occupancy k cycles ahead. Generate a local FU table only
 * for ports with multiple fixed latencies. Every port with fixed-latency writeback emits reservations for the
 * central table to resolve cross-EXU conflicts.
 */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._

/** Write side: reserve latency slots at dequeue and release on data0/data1 block. */
class AnsFuBusyTableWrite(
  val fuLatencyMap: Map[Int, Int],
  val tableSize:    Int,
) extends Module {
  require(tableSize >= 2)
  require(fuLatencyMap.values.forall(lat => lat >= 0 && lat < tableSize), "FU latency exceeds busy-table capacity")

  val io = IO(new Bundle {
    val deqValid  = Input(Bool())
    val deqFuType = Input(FuType())
    val data0Resp = Flipped(Valid(new IssueEntryResponse()))
    val data1Resp = Flipped(Valid(new IssueEntryResponse()))
    val busyTable = Output(UInt(tableSize.W))
  })

  val latMapped: Map[Int, Seq[Int]] =
    fuLatencyMap.toSeq.groupBy(_._2).view.mapValues(_.map(_._1)).toMap

  val table = RegInit(0.U(tableSize.W))

  def matchVec(fuType: UInt): UInt =
    VecInit((0 until tableSize).map { lat =>
      latMapped.getOrElse(lat, Seq.empty).map(f => fuType === f.U).foldLeft(false.B)(_ || _)
    }).asUInt

  val deqMatch   = matchVec(io.deqFuType)
  val data0Match = matchVec(io.data0Resp.bits.fuType)
  val data1Match = matchVec(io.data1Resp.bits.fuType)

  val data0Fail = io.data0Resp.valid && IssueRespType.isBlocked(io.data0Resp.bits.resp)
  val data1Fail = io.data1Resp.valid && IssueRespType.isBlocked(io.data1Resp.bits.resp)

  val shift           = (table >> 1).asUInt
  val deqSetShift     = Mux(io.deqValid, deqMatch >> 1, 0.U(tableSize.W))
  val data0ClearShift = Mux(data0Fail, data0Match >> 2, 0.U(tableSize.W))
  val data1ClearShift = Mux(data1Fail, data1Match >> 3, 0.U(tableSize.W))

  table := shift & (~data0ClearShift).asUInt & (~data1ClearShift).asUInt | deqSetShift

  io.busyTable := table
}

/** Read side: convert occupancy into a mask of entries that cannot issue. */
class AnsFuBusyTableRead(
  val fuLatencyMap: Map[Int, Int],
  val numEntries:   Int,
  val tableSize:    Int,
) extends Module {
  require(numEntries > 0 && tableSize >= 2)
  require(fuLatencyMap.values.forall(lat => lat >= 0 && lat < tableSize), "FU latency exceeds busy-table capacity")
  val io = IO(new Bundle {
    val fuBusyTable = Input(UInt(tableSize.W))
    val fuTypeVec   = Input(Vec(numEntries, FuType()))
    val mask        = Output(UInt(numEntries.W))
  })

  val latMapped: Map[Int, Seq[Int]] =
    fuLatencyMap.toSeq.groupBy(_._2).view.mapValues(_.map(_._1)).toMap

  val busyVec = io.fuBusyTable.asBools

  io.mask := (0 until tableSize)
    .map { lat =>
      val hitFuTypes = latMapped.getOrElse(lat, Seq.empty)
      val hitVec     = VecInit(io.fuTypeVec.map { fuType =>
        hitFuTypes.map(t => fuType === t.U).foldLeft(false.B)(_ || _)
      }).asUInt
      Mux(busyVec(lat), hitVec, 0.U(numEntries.W))
    }
    .foldLeft(0.U(numEntries.W))(_ | _)
}
