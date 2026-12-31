// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* PRF read-port arbitration. Sources sharing a physical port use configured priority, then EXU/source order. Address and grant use
 * the same winnerOH so winner addresses cannot be ORed together. Inactive sources do not block; DataPath returns
 * data0 block for requests that lose arbitration.
 */
package ansercore.backend.datapath

import chisel3._
import chisel3.util._

class RFReadArbiterIO(
  val nPorts:    Int,
  val nEXU:      Int,
  val numSrc:    Int,
  val addrWidth: Int,
  val prf:       Option[RegFileParams] = None,
) extends Bundle {
  val boostEXUOH = Input(UInt(nEXU.W))
  val reqValid   = Input(Vec(nEXU, Vec(numSrc, Bool())))
  val reqAddr    = Input(Vec(nEXU, Vec(numSrc, UInt(addrWidth.W))))

  val selection = prf.map(p => Output(Vec(nPorts, new RegFileSelection(p.entriesPerBank, p.numAddrBanks))))
  val portAddr  = Output(Vec(nPorts, UInt(addrWidth.W)))
  val denied    = Output(Vec(nEXU, Bool()))
  val grant     = Output(Vec(nEXU, Vec(numSrc, Bool())))
}

class RFReadArbiter(
  val groups:    Map[Int, Seq[ReadPortMember]],
  val nPorts:    Int,
  val nEXU:      Int,
  val numSrc:    Int,
  val addrWidth: Int,
  val prf:       Option[RegFileParams] = None,
) extends Module {
  val io = IO(new RFReadArbiterIO(nPorts, nEXU, numSrc, addrWidth, prf))

  for {
    e <- 0 until nEXU
    s <- 0 until numSrc
  } {
    io.grant(e)(s) := true.B
  }
  io.portAddr.foreach(_ := 0.U)
  io.selection.foreach(_.foreach(sel => sel := 0.U.asTypeOf(sel)))

  // A later source normally loses. A boost reverses this pair only if
  // the sources belong to different EXUs. Fold all ports for each EXU
  // before the late boost arrives, keeping the address mux off this path.
  private val conflicts = for {
    (_, members) <- groups.toSeq.sortBy(_._1)
    (late, i)    <- members.zipWithIndex
    early        <- members.take(i)
  } yield (early.exuIdx, late.exuIdx, io.reqValid(early.exuIdx)(early.srcIdx) && io.reqValid(late.exuIdx)(late.srcIdx))

  for (e <- 0 until nEXU) {
    def any(xs: Seq[Bool]): Bool = xs.reduceOption(_ || _).getOrElse(false.B)
    val self                     = any(conflicts.collect { case (a, b, hit) if a == e && b == e => hit })
    val lower                    = any(conflicts.collect { case (a, b, hit) if a != e && b == e => hit })
    val stolen                   = for (b <- 0 until nEXU if b != e) yield {
      val overlap = any(conflicts.collect { case (first, last, hit) if first == e && last == b => hit })
      io.boostEXUOH(b) && overlap
    }
    io.denied(e) := self || (lower && !io.boostEXUOH(e)) || any(stolen)
    assert(io.denied(e) === !io.grant(e).asUInt.andR, "read retry disagrees with source grants")
  }

  for ((port, members) <- groups.toSeq.sortBy(_._1)) {
    require(port >= 0 && port < nPorts, s"read port $port out of range")
    val requests  = VecInit(members.map(m => io.reqValid(m.exuIdx)(m.srcIdx)))
    // An EXU boost applies to every read simultaneously. Compute ordinary
    // priority and priority within each owner before the global boost arrives.
    val boosted   = members.indices.map(i => requests(i) && io.boostEXUOH(members(i).exuIdx))
    val winnerOH  = VecInit(members.indices.map { i =>
      val member       = members(i)
      val owner        = member.exuIdx
      val earlier      = members.indices.take(i)
      val sameOwner    = earlier.filter(j => members(j).exuIdx == owner)
      val selfConflict = sameOwner.map(requests(_)).foldLeft(false.B)(_ || _)
      val lostPriority = earlier.map(requests(_)).foldLeft(false.B)(_ || _) && !io.boostEXUOH(owner)
      val stolen       = members.indices.filter(j => members(j).exuIdx != owner).map(boosted(_)).foldLeft(false.B)(_ || _)
      val denied       = requests(i) && (selfConflict || lostPriority || stolen)
      io.grant(owner)(member.srcIdx) := !denied
      requests(i) && !denied
    }).asUInt
    assert(PopCount(io.boostEXUOH) <= 1.U, "read ports must share a single boost owner")
    val ref       = VecInit(boosted).asUInt
    assert(winnerOH === PriorityEncoderOH(Mux(ref.orR, ref, requests.asUInt)), "read-port priority mismatch")
    val addresses = VecInit(members.map(m => io.reqAddr(m.exuIdx)(m.srcIdx)))

    io.portAddr(port) := Mux1H(winnerOH, addresses)
    prf.foreach { p =>
      def decode(a: UInt) = RegFileSelection(a, p.entriesPerBank, p.numAddrBanks)
      val sel             = io.selection.get(port)
      sel := Mux1H(winnerOH, addresses.map(decode))
      when(requests.asUInt.orR) {
        assert(sel.asUInt === decode(io.portAddr(port)).asUInt, "read select and grant disagree")
      }
    }
  }
}
