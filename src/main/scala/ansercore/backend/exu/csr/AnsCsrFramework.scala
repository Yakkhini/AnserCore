package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import scala.collection.immutable.ListMap

sealed trait AnsCsrAccess
object AnsCsrAccess {
  case object RO   extends AnsCsrAccess
  case object RW   extends AnsCsrAccess
  case object WARL extends AnsCsrAccess
  case object WLRL extends AnsCsrAccess
}

/** Pure elaboration metadata; never inferred from Chisel's Bundle packing order. */
final case class AnsCsrFieldDef(
  name:         String,
  msb:          Int,
  lsb:          Int,
  access:       AnsCsrAccess,
  description:  String,
  reset:        BigInt      = 0,
  legalValues:  Seq[BigInt] = Seq.empty,
  illegalValue: BigInt      = 0,
  stored:       Boolean     = true,
) {
  require(name.nonEmpty && description.nonEmpty)
  require(lsb >= 0 && msb >= lsb && msb < 64)
  val width: Int                                  = msb - lsb + 1
  val max: BigInt                                 = (BigInt(1) << width) - 1
  val mask: BigInt                                = max << lsb
  require(reset >= 0 && reset <= max && illegalValue >= 0 && illegalValue <= max)
  require(legalValues.distinct.size == legalValues.size && legalValues.forall(v => v >= 0 && v <= max))
  require(legalValues.isEmpty || legalValues.contains(reset))
  require(access != AnsCsrAccess.WARL || legalValues.isEmpty || legalValues.contains(illegalValue))
  def extract(value: UInt): UInt                  = value(msb, lsb)
  def legal(value: UInt): Bool                    = if (legalValues.isEmpty) true.B
  else
    legalValues.map(v => value === v.U(width.W)).reduce(_ || _)
  def softwareValue(value: UInt, old: UInt): UInt = access match {
    case AnsCsrAccess.RO   => old
    case AnsCsrAccess.RW   => value
    case AnsCsrAccess.WARL =>
      if (legalValues.isEmpty) value
      else
        MuxLookup(value, illegalValue.U(width.W))(legalValues.map(v => v.U(width.W) -> v.U(width.W)))
    // WLRL permits implementation-specific illegal writes; choose deterministic retain-old.
    case AnsCsrAccess.WLRL => Mux(legal(value), value, old)
  }
}

object AnsCsrLayout {
  def check(fields: Seq[AnsCsrFieldDef]): Unit                              = {
    require(fields.map(_.name).distinct.size == fields.size, "duplicate CSR field name")
    require(fields.map(_.mask).sum == fields.foldLeft(BigInt(0))(_ | _.mask), "overlapping CSR fields")
  }
  def mask(fields: Seq[AnsCsrFieldDef]): BigInt                             = fields.foldLeft(BigInt(0))(_ | _.mask)
  def pack(fields: Seq[AnsCsrFieldDef])(read: AnsCsrFieldDef => UInt): UInt =
    fields
      .map { f =>
        val value = read(f)
        require(value.getWidth == f.width, s"${f.name}: expected ${f.width} bits, got ${value.getWidth}")
        val upper = if (f.msb < 63) Seq(0.U((63 - f.msb).W)) else Seq.empty
        val lower = if (f.lsb > 0) Seq(0.U(f.lsb.W)) else Seq.empty
        Cat(upper ++ Seq(value) ++ lower)
      }
      .foldLeft(0.U(64.W))(_ | _)
}

/** Width-checked hardware field, carrying its architectural type and legal-value metadata. */
class AnsCsrEnumType(val definition: AnsCsrFieldDef) extends Bundle {
  val value = UInt(definition.width.W)
}

class AnsCsrBundle(val fields: Seq[AnsCsrFieldDef]) extends Record {
  AnsCsrLayout.check(fields)
  val elements: ListMap[String, Data]    = ListMap.from(fields.map(f => f.name -> new AnsCsrEnumType(f)))
  def apply(field: AnsCsrFieldDef): UInt = {
    require(fields.contains(field), s"unbound field ${field.name}")
    elements(field.name).asInstanceOf[AnsCsrEnumType].value
  }
  def encoded: UInt                      = AnsCsrLayout.pack(fields)(apply)
}

/** Explicit field enables permit independent updates in the same cycle. */
class AnsCsrUpdate(val fields: Seq[AnsCsrFieldDef]) extends Record {
  AnsCsrLayout.check(fields)
  val elements: ListMap[String, Data]                              = ListMap.from(fields.map(f => f.name -> Valid(UInt(f.width.W))))
  def apply(field: AnsCsrFieldDef): Valid[UInt]                    = {
    require(fields.contains(field), s"unbound update ${field.name}")
    elements(field.name).asInstanceOf[Valid[UInt]]
  }
  def clear(): Unit                                                = fields.foreach { f =>
    apply(f).valid := false.B
    apply(f).bits  := 0.U
  }
  def set(field: AnsCsrFieldDef, enabled: Bool, value: UInt): Unit = {
    require(value.getWidth <= field.width, s"update wider than ${field.name}")
    apply(field).valid := enabled
    apply(field).bits  := value
  }
  def connectFrom(source: AnsCsrUpdate): Unit                      = {
    require(source.fields.forall(fields.contains), "event updates an unowned CSR field")
    source.fields.foreach(f => apply(f) := source(f))
  }
}

class AnsCsrFieldWrite extends Bundle {
  val valid = Bool()
  val data  = UInt(64.W)
  val mask  = UInt(64.W)
}

/** Common storage engine. Local updates < software writes < mutually-exclusive architectural events. */
class AnsCsrRegister(val definition: AnsCsrDefinition) extends Module {
  override def desiredName: String = "AnsCsr_" + definition.name
  val storedFields                 = definition.fields.filter(_.stored)
  val io                           = IO(new Bundle {
    val write = Input(new AnsCsrFieldWrite)
    val event = Input(new AnsCsrUpdate(storedFields))
    val value = Output(new AnsCsrBundle(storedFields))
    val raw   = Output(UInt(64.W))
    val read  = Output(UInt(64.W))
  })
  protected val reg                = Reg(new AnsCsrBundle(storedFields))
  protected val local              = Wire(new AnsCsrUpdate(storedFields))
  local.clear()
  for (f <- storedFields) {
    val softwareWrite = io.write.valid && (io.write.mask & f.mask.U(64.W)).orR
    when(softwareWrite) {
      assert((io.write.mask & f.mask.U(64.W)) === f.mask.U(64.W), "partial CSR field write mask")
    }
    when(reset.asBool)(reg(f) := f.reset.U(f.width.W))
      .otherwise {
        when(local(f).valid)(reg(f)    := local(f).bits)
        when(softwareWrite)(reg(f)     := f.softwareValue(f.extract(io.write.data), reg(f)))
        when(io.event(f).valid)(reg(f) := io.event(f).bits)
      }
    when(io.event(f).valid)(assert(!io.write.valid, "CSR write and trap/xRET overlap"))
  }
  io.value := reg
  io.raw  := reg.encoded
  io.read := AnsCsrLayout.pack(definition.fields)(f => if (f.stored) reg(f) else f.reset.U(f.width.W))
}

/** Actual elaborated access entry: known/read/write/policy all use this same binding. */
final case class AnsCsrBinding(
  definition: AnsCsrDefinition,
  read:       UInt,
  rmw:        UInt,
  write:      (Bool, UInt) => Unit,
)
