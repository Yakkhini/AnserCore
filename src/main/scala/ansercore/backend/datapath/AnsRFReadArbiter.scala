/* PRF read-port arbitration. Sources sharing a physical port use configured priority, then EXU/source order. Address and grant use
 * the same winnerOH so winner addresses cannot be ORed together. Inactive sources do not block; DataPath returns
 * data0 block for requests that lose arbitration.
 */
package ansercore.backend.datapath

import chisel3._
import chisel3.util._

class AnsRFReadArbiterIO(
  val nPorts:    Int,
  val nExu:      Int,
  val numSrc:    Int,
  val addrWidth: Int,
) extends Bundle {
  val boostExuOH = Input(UInt(nExu.W))
  val reqValid   = Input(Vec(nExu, Vec(numSrc, Bool())))
  val reqAddr    = Input(Vec(nExu, Vec(numSrc, UInt(addrWidth.W))))

  val portAddr = Output(Vec(nPorts, UInt(addrWidth.W)))
  val grant    = Output(Vec(nExu, Vec(numSrc, Bool())))
}

class AnsRFReadArbiter(
  val groups:    Map[Int, Seq[AnsReadPortMember]],
  val nPorts:    Int,
  val nExu:      Int,
  val numSrc:    Int,
  val addrWidth: Int,
) extends Module {
  val io = IO(new AnsRFReadArbiterIO(nPorts, nExu, numSrc, addrWidth))

  for {
    e <- 0 until nExu
    s <- 0 until numSrc
  } {
    io.grant(e)(s) := true.B
  }
  io.portAddr.foreach(_ := 0.U)

  for ((port, members) <- groups.toSeq.sortBy(_._1)) {
    require(port >= 0 && port < nPorts, s"read port $port out of range")
    val requests  = VecInit(members.map(m => io.reqValid(m.exuIdx)(m.srcIdx)))
    val boosted   = VecInit(members.zipWithIndex.map { case (m, i) => requests(i) && io.boostExuOH(m.exuIdx) }).asUInt
    val winnerOH  = PriorityEncoderOH(Mux(boosted.orR, boosted, requests.asUInt))
    val addresses = VecInit(members.map(m => io.reqAddr(m.exuIdx)(m.srcIdx)))

    io.portAddr(port) := Mux1H(winnerOH, addresses)
    members.zipWithIndex.foreach { case (member, i) =>
      io.grant(member.exuIdx)(member.srcIdx) := !requests(i) || winnerOH(i)
    }
  }
}
