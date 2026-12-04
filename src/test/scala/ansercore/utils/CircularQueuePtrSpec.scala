package ansercore.utils

import chisel3._
import chisel3.util._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ansercore.backend.rename.AnsFreeListPtr
import ansercore.backend.rob.{AnsRobParams, AnsRobPtr}
import ansercore.backend.Bundles.{BundleParams, FtqPtr}

private class CircularPtrProbe(size: Int) extends Module with HasCircularQueuePtrHelper {
  private val width         = log2Ceil(size) + 1
  val io                    = IO(new Bundle {
    val head      = Input(UInt(width.W))
    val tail      = Input(UInt(width.W))
    val step      = Input(UInt(width.W))
    val advance   = Input(Bool())
    val retreat   = Input(Bool())
    val plus      = Output(UInt(width.W))
    val minus     = Output(UInt(width.W))
    val roundTrip = Output(UInt(width.W))
    val packed    = Output(UInt(width.W))
    val position  = Output(UInt(width.W))
    val oneHot    = Output(UInt(size.W))
    val distance  = Output(UInt(width.W))
    val free      = Output(UInt(width.W))
    val full      = Output(Bool())
    val empty     = Output(Bool())
    val after     = Output(Bool())
    val before    = Output(Bool())
    val atLeast   = Output(Bool())
    val atMost    = Output(Bool())
    val same      = Output(Bool())
  })
  val head                  = CircularQueuePtr.fromUInt(io.head, new AnsFreeListPtr(size))
  val tail                  = CircularQueuePtr.fromUInt(io.tail, new AnsFreeListPtr(size))
  val plus: AnsFreeListPtr  = head + io.step
  val minus: AnsFreeListPtr = head - io.step
  val position              = RegInit(0.U.asTypeOf(new AnsFreeListPtr(size)))
  when(io.advance)(position := Mux(io.retreat, position - io.step, position + io.step))
  io.plus := plus.toUInt
  io.minus := minus.toUInt
  io.roundTrip := head.toUInt
  io.packed := head.asUInt
  io.position := position.toUInt
  io.oneHot := head.toOH
  io.distance := distanceBetween(tail, head)
  io.free := CircularQueuePtrHelper.freeEntries(tail, head)
  io.full := isFull(tail, head)
  io.empty := isEmpty(tail, head)
  io.after := tail.isAfter(head)
  io.before := head.isBefore(tail)
  io.atLeast := tail >= head
  io.atMost := head <= tail
  io.same := head === tail
}

private class InvalidPointerProbe(leftSize: Int, rightSize: Int, compare: Boolean) extends Module {
  val left  = Wire(new AnsFreeListPtr(leftSize))
  val right = Wire(new AnsFreeListPtr(rightSize))
  left  := 0.U.asTypeOf(left)
  right := 0.U.asTypeOf(right)
  val out = IO(Output(Bool()))
  out := (if (compare) left === right else CircularQueuePtrHelper.isFull(left, right))
}

private class DomainEncodingProbe extends Module {
  val config             = AnsRobParams()
  val io                 = IO(new Bundle {
    val rob        = Input(UInt(config.ptrWidth.W))
    val ftq        = Input(UInt(7.W))
    val robEncoded = Output(UInt(config.ptrWidth.W))
    val robPacked  = Output(UInt(config.ptrWidth.W))
    val robBank    = Output(UInt(config.bankAddrWidth.W))
    val ftqEncoded = Output(UInt(7.W))
    val ftqPacked  = Output(UInt(7.W))
  })
  val rob                = AnsRobPtr.fromUInt(io.rob, config)
  val nextRob: AnsRobPtr = rob.next
  val ftq                = CircularQueuePtr.fromUInt(io.ftq, new FtqPtr(BundleParams()))
  val nextFtq: FtqPtr    = ftq.next
  io.robEncoded := rob.toUInt
  io.robPacked  := rob.asUInt
  io.robBank    := nextRob.bank
  io.ftqEncoded := (nextFtq - 1.U).toUInt
  io.ftqPacked  := ftq.asUInt
}

class CircularQueuePtrSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "CircularQueuePtr"

  for (size <- Seq(4, 64, 128, 180, 512)) {
    it should s"preserve arithmetic and queue distances across repeated wraps at capacity $size" in {
      test(new CircularPtrProbe(size)) { d =>
        val width                  = log2Ceil(size)
        def modulo(n: Int): Int    = Math.floorMod(n, 2 * size)
        def encode(n: Int): BigInt = {
          val position = modulo(n)
          BigInt(position % size) | (BigInt(position / size) << width)
        }
        d.io.advance.poke(false.B)
        d.io.retreat.poke(false.B)
        val rng                    = new scala.util.Random(size)
        val edgeCases              = for {
          head     <- Seq(0, size - 1, size, 2 * size - 1)
          count    <- Seq(0, 1, size - 1, size)
          occupied <- Seq(0, 1, size - 1, size)
        } yield (head, count, occupied)
        val randomCases            = Seq.fill(80)((rng.nextInt(2 * size), rng.nextInt(size + 1), rng.nextInt(size + 1)))
        for ((head, count, occupied) <- edgeCases ++ randomCases) {
          d.io.head.poke(encode(head).U)
          d.io.tail.poke(encode(head + occupied).U)
          d.io.step.poke(count.U)
          d.io.plus.expect(encode(head + count).U)
          d.io.minus.expect(encode(head - count).U)
          d.io.roundTrip.expect(encode(head).U)
          d.io.packed.expect(encode(head).U)
          d.io.oneHot.expect((BigInt(1) << (head % size)).U)
          d.io.distance.expect(occupied.U)
          d.io.free.expect((size - occupied).U)
          d.io.full.expect((occupied == size).B)
          d.io.empty.expect((occupied == 0).B)
          d.io.same.expect((occupied == 0).B)
          if (occupied < size) {
            d.io.after.expect((occupied > 0).B)
            d.io.before.expect((occupied > 0).B)
            d.io.atLeast.expect(true.B)
            d.io.atMost.expect(true.B)
          }
        }
        var position               = 0
        d.io.advance.poke(true.B)
        for (cycle <- 0 until 90) {
          val step      = if (cycle % 3 == 0) size else rng.nextInt(size + 1)
          val backwards = cycle % 4 == 0
          d.io.step.poke(step.U)
          d.io.retreat.poke(backwards.B)
          position = modulo(position + (if (backwards) -step else step))
          d.clock.step()
          d.io.position.expect(encode(position).U)
        }
      }
    }
  }

  it should "preserve ROB and FTQ encoding and concrete return types" in {
    test(new DomainEncodingProbe) { d =>
      for {
        rob <- Seq(0, 7, 127, 128, 255)
        ftq <- Seq(0, 63, 64, 127)
      } {
        d.io.rob.poke(rob.U); d.io.ftq.poke(ftq.U)
        d.io.robEncoded.expect(rob.U); d.io.robPacked.expect(rob.U)
        d.io.robBank.expect(((rob + 1) % 8).U)
        d.io.ftqEncoded.expect(ftq.U); d.io.ftqPacked.expect(ftq.U)
      }
    }
  }

  it should "reject invalid capacities and mismatched rings during elaboration" in {
    for (compare <- Seq(false, true)) {
      intercept[IllegalArgumentException](test(new InvalidPointerProbe(4, 8, compare))(_ => ()))
    }
    intercept[IllegalArgumentException](test(new InvalidPointerProbe(1, 1, true))(_ => ()))
  }

  it should "reject cross-domain pointer comparisons at Scala compile time" in {
    assertDoesNotCompile("""
      import ansercore.backend.rob._
      val rob = new AnsRobPtr()
      val rab = new AnsRabPtr(512)
      rob.samePtr(rab)
    """)
    assertDoesNotCompile("""
      import ansercore.backend.rob._
      import ansercore.utils.CircularQueuePtrHelper
      CircularQueuePtrHelper.distanceBetween(new AnsRobPtr(), new AnsRabPtr(512))
    """)
  }
}
