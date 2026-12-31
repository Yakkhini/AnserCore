// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

/* Age matrix selecting the oldest eligible entry, following XiangShan AgeDetector without XSModule/Parameters.
 * Store only the upper triangle; the diagonal is true. Enqueue clears the row and sets the column to make the new
 * entry youngest. Lower enqueue ports are older on simultaneous allocation. EnqEntry and ComplexEntry pools each
 * own one matrix.
 */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

class AgeDetector(numEntries: Int, numEnq: Int, numDeq: Int) extends Module {
  require(numEntries > 0 && numEnq > 0 && numDeq > 0)

  val io = IO(new Bundle {
    val enq      = Vec(numEnq, Input(UInt(numEntries.W)))
    val canIssue = Vec(numDeq, Input(UInt(numEntries.W)))
    val out      = Vec(numDeq, Output(UInt(numEntries.W)))
  })

  // age(i)(j) means entry i is older than entry j.
  val age     = Seq.fill(numEntries)(Seq.fill(numEntries)(RegInit(false.B)))
  val nextAge = Seq.fill(numEntries)(Seq.fill(numEntries)(Wire(Bool())))

  def getAge(row: Int, col: Int): Bool =
    if (row < col) age(row)(col)
    else if (row == col) true.B
    else !age(col)(row)

  def isEnq(i: Int): Bool = VecInit(io.enq.map(_(i))).asUInt.orR

  def isEnqBefore(i: Int, numPorts: Int): Bool =
    if (numPorts == 0) false.B else VecInit(io.enq.take(numPorts).map(_(i))).asUInt.orR

  for ((row, i) <- nextAge.zipWithIndex) {
    for ((elem, j) <- row.zipWithIndex) {
      if (i == j) {
        elem := true.B
      } else if (i < j) {
        when(isEnq(i) && isEnq(j)) {
          val sel    = io.enq.map(_(i))
          val result = (0 until numEnq).map(k => isEnqBefore(j, k))
          elem := !Mux1H(sel, result)
        }.elsewhen(isEnq(i)) {
          elem := false.B
        }.elsewhen(isEnq(j)) {
          elem := true.B
        }.otherwise {
          elem := getAge(i, j)
        }
      } else {
        elem := !nextAge(j)(i)
      }
      age(i)(j) := Mux(isEnq(i) || isEnq(j), elem, age(i)(j))
    }
  }

  def oldest(get: (Int, Int) => Bool, canIssue: UInt): UInt =
    VecInit((0 until numEntries).map { i =>
      val older = VecInit((0 until numEntries).map(j => !get(i, j))).asUInt
      canIssue(i) && !(older & canIssue).orR
    }).asUInt

  io.out.zip(io.canIssue).foreach { case (out, canIssue) => out := oldest(getAge, canIssue) }

  for (i <- 0 until numEnq) {
    when(PopCount(io.enq(i)) > 1.U) {
      assert(false.B, s"enq port $i must be one-hot")
    }
  }
}

object AgeDetector {
  def apply(numEntries: Int, enq: Vec[UInt], canIssue: Vec[UInt]): Vec[Valid[UInt]] = {
    val age = Module(new AgeDetector(numEntries, enq.length, canIssue.length))
    age.io.enq      := enq
    age.io.canIssue := canIssue
    val outVec = Wire(Vec(canIssue.length, Valid(UInt(numEntries.W))))
    outVec.zipWithIndex.foreach { case (out, i) =>
      out.valid := canIssue(i).orR
      out.bits  := age.io.out(i)
      when(out.valid) {
        assert(PopCount(out.bits) === 1.U, "age detector must select exactly one entry")
      }
    }
    outVec
  }
}
