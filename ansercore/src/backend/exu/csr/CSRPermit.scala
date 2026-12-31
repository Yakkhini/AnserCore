// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

class CSRPermitState  extends Bundle {
  val privilege  = UInt(2.W)
  val fs         = UInt(2.W)
  val frm        = UInt(3.W)
  val tsr        = Bool()
  val tw         = Bool()
  val tvm        = Bool()
  val mcounteren = UInt(3.W)
  val scounteren = UInt(3.W)
  val stce       = Bool()
}
class CSRAccessPermit extends Module {
  val io = IO(new Bundle {
    val privilege        = Input(UInt(2.W))
    val known            = Input(Bool())
    val minimumPrivilege = Input(UInt(2.W))
    val readOnly         = Input(Bool())
    val write            = Input(Bool())
    val illegal          = Output(Bool())
  })
  io.illegal := !io.known || io.privilege < io.minimumPrivilege || (io.write && io.readOnly)
}
class CSRStatePermit  extends Module {
  val io            = IO(new Bundle {
    val state   = Input(new CSRPermitState)
    val address = Input(UInt(12.W))
    val illegal = Output(Bool())
  })
  import CSRAddress._
  val s             = io.state
  val counter       = io.address === cycle.U || io.address === time.U || io.address === instret.U
  val index         = io.address(1, 0)
  val counterDenied = counter && s.privilege =/= Privilege.MValue &&
    (!s.mcounteren(index) || (s.privilege === Privilege.UValue && !s.scounteren(index)))
  val timerDenied   = io.address === stimecmp.U && s.privilege =/= Privilege.MValue && (!s.stce || !s.mcounteren(1))
  val fpDenied      = Seq(fflags, frm, fcsr).map(a => io.address === a.U).reduce(_ || _) && s.fs === 0.U
  io.illegal := counterDenied || timerDenied || fpDenied
}
class CSRSystemPermit extends Module {
  val io = IO(new Bundle {
    val privilege     = Input(UInt(2.W))
    val tsr           = Input(Bool())
    val tw            = Input(Bool())
    val tvm           = Input(Bool())
    val mretIllegal   = Output(Bool())
    val sretIllegal   = Output(Bool())
    val wfiIllegal    = Output(Bool())
    val sfenceIllegal = Output(Bool())
  })
  io.mretIllegal := io.privilege =/= Privilege.MValue
  io.sretIllegal   := io.privilege === Privilege.UValue || (io.privilege === Privilege.SValue && io.tsr)
  io.wfiIllegal    := io.privilege === Privilege.UValue || (io.privilege =/= Privilege.MValue && io.tw)
  io.sfenceIllegal := io.privilege === Privilege.UValue || (io.privilege === Privilege.SValue && io.tvm)
}
class CSRPermit       extends Module {
  val io     = IO(new Bundle {
    val state      = Input(new CSRPermitState)
    val addr       = Input(UInt(12.W))
    val op         = Input(FUOpType())
    val access     = Input(new CSRAccessResult)
    val write      = Input(Bool())
    val illegal    = Output(Bool())
    val legalWrite = Output(Bool())
    val legalMRET  = Output(Bool())
    val legalSRET  = Output(Bool())
    val decode     = Output(new CSRDecodeState)
  })
  val access = Module(new CSRAccessPermit)
  val state  = Module(new CSRStatePermit)
  val system = Module(new CSRSystemPermit)
  access.io.privilege            := io.state.privilege
  access.io.known                := io.access.known
  access.io.minimumPrivilege     := io.access.minimumPrivilege
  access.io.readOnly             := io.access.readOnly
  access.io.write                := io.write
  state.io.state                 := io.state
  state.io.address               := io.addr
  system.io.privilege            := io.state.privilege
  system.io.tsr                  := io.state.tsr
  system.io.tw                   := io.state.tw
  system.io.tvm                  := io.state.tvm
  io.illegal                     := Mux(
    CSROpType.isCSRAccess(io.op),
    access.io.illegal || state.io.illegal,
    MuxLookup(io.op, true.B)(
      Seq(
        CSROpType.ecall  -> false.B,
        CSROpType.ebreak -> false.B,
        CSROpType.mret   -> system.io.mretIllegal,
        CSROpType.sret   -> system.io.sretIllegal,
        CSROpType.wfi    -> system.io.wfiIllegal,
      )
    ),
  )
  io.legalWrite                  := io.write && !io.illegal
  io.legalMRET                   := io.op === CSROpType.mret && !io.illegal
  io.legalSRET                   := io.op === CSROpType.sret && !io.illegal
  io.decode                      := 0.U.asTypeOf(io.decode)
  io.decode.fsOff                := io.state.fs === 0.U
  io.decode.frmIllegal           := io.state.frm > 4.U
  io.decode.mretIllegal          := system.io.mretIllegal
  io.decode.sretIllegal          := system.io.sretIllegal
  io.decode.wfiIllegal           := system.io.wfiIllegal
  io.decode.wrsNTOIllegal        := true.B
  io.decode.sfenceVMAIllegal     := system.io.sfenceIllegal
  io.decode.cboZeroIllegal       := io.state.privilege =/= Privilege.MValue
  io.decode.cboCleanFlushIllegal := io.state.privilege =/= Privilege.MValue
  io.decode.cboInvalIllegal      := io.state.privilege =/= Privilege.MValue
}
