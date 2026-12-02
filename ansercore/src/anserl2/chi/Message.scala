/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.chi

import anserl2.{CHIParams, CacheParams}
import chisel3._
import chisel3.util._

object Issue {
  val B  = "B"
  val C  = "C"
  val Eb = "E.b"
}

object CHICohStates {
  val width                                       = 3
  def I                                           = "b000".U(width.W)
  def SC                                          = "b001".U(width.W)
  def UC                                          = "b010".U(width.W)
  def UD                                          = "b010".U(width.W)
  def SD                                          = "b011".U(width.W)
  def PassDirty                                   = "b100".U(width.W)
  def setPD(state: UInt, pd: Bool = true.B): UInt = state | Mux(pd, PassDirty, 0.U)
  def I_PD                                        = setPD(I)
  def SC_PD                                       = setPD(SC)
  def UC_PD                                       = setPD(UC)
  def UD_PD                                       = setPD(UD)
  def SD_PD                                       = setPD(SD)
}

object OrderEncodings {
  val width                             = 2
  def None                              = "b00".U(width.W)
  def RequestAccepted                   = "b01".U(width.W)
  def RequestOrder                      = "b10".U(width.W)
  def OWO                               = RequestOrder
  def EndpointOrder                     = "b11".U(width.W)
  def isRequestOrder(order: UInt): Bool = order >= RequestOrder
}

object RespErrEncodings {
  val width = 2
  def OK    = "b00".U(width.W)
  def EXOK  = "b01".U(width.W)
  def DERR  = "b10".U(width.W)
  def NDERR = "b11".U(width.W)
}

trait HasCHIMsgParameters {
  val d: CHIParams
  val issue                                              = Issue.Eb
  def after(x:               String, y: String): Boolean = x.compareTo(y) >= 0
  def B_FIELD[T <: Data](x:  T): T                       = x
  def C_FIELD[T <: Data](x:  T): Option[T]               = Some(x)
  def Eb_FIELD[T <: Data](x: T): T                       = x
  def enableNS                                           = false.B
  def QOS_WIDTH                                          = 4
  def NODEID_WIDTH                                       = d.nodeIdBits
  def TGTID_WIDTH                                        = d.nodeIdBits
  def SRCID_WIDTH                                        = d.nodeIdBits
  def TXNID_WIDTH                                        = d.txnIdBits
  def LPID_WITH_PADDING_WIDTH                            = 8
  def LPID_WIDTH                                         = 5
  def RETURNNID_WIDTH                                    = d.nodeIdBits
  def RETURNTXNID_WIDTH                                  = d.txnIdBits
  def STASHNID_WIDTH                                     = d.nodeIdBits
  def STASHLPID_WIDTH                                    = 5
  def TAGOP_WIDTH                                        = 2
  def REQ_OPCODE_WIDTH                                   = d.reqOpcodeBits
  def RSP_OPCODE_WIDTH                                   = d.rspOpcodeBits
  def SNP_OPCODE_WIDTH                                   = d.snpOpcodeBits
  def DAT_OPCODE_WIDTH                                   = d.datOpcodeBits
  def OPCODE_WIDTH                                       =
    math.max(REQ_OPCODE_WIDTH, math.max(RSP_OPCODE_WIDTH, math.max(SNP_OPCODE_WIDTH, DAT_OPCODE_WIDTH)))
  def ADDR_WIDTH                                         = d.addrBits
  def SNP_ADDR_WIDTH                                     = d.addrBits - 3
  def SIZE_WIDTH                                         = 3
  def PCRDTYPE_WIDTH                                     = 4
  def MEMATTR_WIDTH                                      = 4
  def ORDER_WIDTH                                        = 2
  def VMIDEXT_WIDTH                                      = 8
  def FWDNID_WIDTH                                       = d.nodeIdBits
  def FWDTXNID_WIDTH                                     = d.txnIdBits
  def HOMENID_WIDTH                                      = d.nodeIdBits
  def DBID_WIDTH                                         = d.dbidBits
  def RESPERR_WIDTH                                      = d.respErrBits
  def RESP_WIDTH                                         = d.respBits
  def FWDSTATE_WIDTH                                     = d.respBits
  def DATAPULL_WIDTH                                     = 3
  def DATASOURCE_WIDTH                                   = 4
  def CCID_WIDTH                                         = 2
  def DATAID_WIDTH                                       = d.dataIdBits
  def DATA_WIDTH                                         = d.dataBits
  def BE_WIDTH                                           = d.byteEnableBits
  def DATACHECK_WIDTH                                    = d.dataCheckBits
  def POISON_WIDTH                                       = d.poisonBits
  def TAG_WIDTH                                          = d.dataBits / 32
  def TAG_UPDATE_WIDTH                                   = d.dataBits / 128
  def REQ_RSVDC_WIDTH                                    = 4
  def DAT_RSVDC_WIDTH                                    = 4
  def CBUSY_WIDTH                                        = 3
  def MPAM_WIDTH                                         = 11
  def dataCheckMethod: Int                               = d.dataCheck.map(_.toLowerCase).getOrElse("none") match {
    case "oddparity" => 1
    case "secded"    => 2
    case _           => 0
  }
  def enableDataCheck                                    = dataCheckMethod != 0
  def enablePoison                                       = d.enablePoison
}

class MemAttr extends Bundle {
  val allocate  = Bool()
  val cacheable = Bool()
  val device    = Bool()
  val ewa       = Bool()
}
object MemAttr {
  def apply(allocate: Bool, cacheable: Bool, device: Bool, ewa: Bool): MemAttr = {
    val x = Wire(new MemAttr)
    x.allocate := allocate; x.cacheable := cacheable; x.device := device; x.ewa := ewa; x
  }
  def apply(): MemAttr                                                         = apply(false.B, false.B, false.B, false.B)
}

class MPAM extends Bundle {
  val perfMonGroup = UInt(1.W)
  val partID       = UInt(9.W)
  val mpamNS       = Bool()
}
object MPAM {
  def apply(perfMonGroup: UInt, partID: UInt, mpamNS: Bool): MPAM = {
    val x = Wire(new MPAM)
    x.perfMonGroup := perfMonGroup; x.partID := partID; x.mpamNS := mpamNS; x
  }
  def apply(mpamNS: Bool): MPAM                                   = apply(0.U, 0.U, mpamNS)
}

abstract class CHIBundle(val d: CHIParams) extends Bundle with HasCHIMsgParameters

class CHIREQ(d: CHIParams) extends CHIBundle(d) {
  val qos             = UInt(QOS_WIDTH.W)
  val tgtID           = UInt(TGTID_WIDTH.W)
  val srcID           = UInt(SRCID_WIDTH.W)
  val txnID           = UInt(TXNID_WIDTH.W)
  val returnNID       = UInt(RETURNNID_WIDTH.W)
  val stashNIDValid   = Bool()
  val returnTxnID     = UInt(RETURNTXNID_WIDTH.W)
  val opcode          = UInt(REQ_OPCODE_WIDTH.W)
  val size            = UInt(SIZE_WIDTH.W)
  val addr            = UInt(ADDR_WIDTH.W)
  val ns              = Bool()
  val likelyshared    = Bool()
  def likelyShared    = likelyshared
  val allowRetry      = Bool()
  val order           = UInt(ORDER_WIDTH.W)
  val pCrdType        = UInt(PCRDTYPE_WIDTH.W)
  val memAttr         = new MemAttr
  val snpAttr         = Bool()
  val lpIDWithPadding = UInt(LPID_WITH_PADDING_WIDTH.W)
  val snoopMe         = Bool()
  val expCompAck      = Bool()
  val tagOp           = UInt(TAGOP_WIDTH.W)
  val traceTag        = Bool()
  val mpam            = new MPAM
  val rsvdc           = UInt(REQ_RSVDC_WIDTH.W)
}

class CHISNP(d: CHIParams) extends CHIBundle(d) {
  val qos         = UInt(QOS_WIDTH.W)
  val srcID       = UInt(SRCID_WIDTH.W)
  val txnID       = UInt(TXNID_WIDTH.W)
  val fwdNID      = UInt(FWDNID_WIDTH.W)
  val fwdTxnID    = UInt(FWDTXNID_WIDTH.W)
  val opcode      = UInt(SNP_OPCODE_WIDTH.W)
  val addr        = UInt(SNP_ADDR_WIDTH.W)
  val ns          = Bool()
  val doNotGoToSD = Bool()
  val retToSrc    = Bool()
  val traceTag    = Bool()
  val mpam        = new MPAM
}

class CHIDAT(d: CHIParams) extends CHIBundle(d) {
  val qos                        = UInt(QOS_WIDTH.W)
  val tgtID                      = UInt(TGTID_WIDTH.W)
  val srcID                      = UInt(SRCID_WIDTH.W)
  val txnID                      = UInt(TXNID_WIDTH.W)
  val homeNID                    = UInt(HOMENID_WIDTH.W)
  val opcode                     = UInt(DAT_OPCODE_WIDTH.W)
  val respErr                    = UInt(RESPERR_WIDTH.W)
  val resp                       = UInt(RESP_WIDTH.W)
  val dataSource                 = UInt(DATASOURCE_WIDTH.W)
  def fwdState                   = dataSource
  def dataPull                   = dataSource(2, 0)
  def setFwdState(s: UInt): Unit = dataSource := Cat(0.U(1.W), s)
  val cBusy                      = UInt(CBUSY_WIDTH.W)
  val dbID                       = UInt(DBID_WIDTH.W)
  val ccID                       = UInt(CCID_WIDTH.W)
  val dataID                     = UInt(DATAID_WIDTH.W)
  val tagOp                      = UInt(TAGOP_WIDTH.W)
  val tag                        = UInt(TAG_WIDTH.W)
  val tu                         = UInt(TAG_UPDATE_WIDTH.W)
  val traceTag                   = Bool()
  val rsvdc                      = UInt(DAT_RSVDC_WIDTH.W)
  val be                         = UInt(BE_WIDTH.W)
  def byteEnable                 = be
  val data                       = UInt(DATA_WIDTH.W)
  val dataCheck                  = UInt(DATACHECK_WIDTH.W)
  val poison                     = UInt(POISON_WIDTH.W)
}

class CHIRSP(d: CHIParams) extends CHIBundle(d) {
  val qos      = UInt(QOS_WIDTH.W)
  val tgtID    = UInt(TGTID_WIDTH.W)
  val srcID    = UInt(SRCID_WIDTH.W)
  val txnID    = UInt(TXNID_WIDTH.W)
  val opcode   = UInt(RSP_OPCODE_WIDTH.W)
  val respErr  = UInt(RESPERR_WIDTH.W)
  val resp     = UInt(RESP_WIDTH.W)
  val fwdState = UInt(FWDSTATE_WIDTH.W)
  def dataPull = fwdState
  val cBusy    = UInt(CBUSY_WIDTH.W)
  val dbID     = UInt(DBID_WIDTH.W)
  val pCrdType = UInt(PCRDTYPE_WIDTH.W)
  val tagOp    = UInt(TAGOP_WIDTH.W)
  val traceTag = Bool()
}
