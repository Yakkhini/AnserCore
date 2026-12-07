package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

class AnsCsrPermitState  extends Bundle {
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
class AnsCsrAccessPermit extends Module {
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
class AnsCsrStatePermit  extends Module {
  val io            = IO(new Bundle {
    val state   = Input(new AnsCsrPermitState)
    val address = Input(UInt(12.W))
    val illegal = Output(Bool())
  })
  import AnsCsrAddress._
  val s             = io.state
  val counter       = io.address === cycle.U || io.address === time.U || io.address === instret.U
  val index         = io.address(1, 0)
  val counterDenied = counter && s.privilege =/= AnsPrivilege.MValue &&
    (!s.mcounteren(index) || (s.privilege === AnsPrivilege.UValue && !s.scounteren(index)))
  val timerDenied   = io.address === stimecmp.U && s.privilege =/= AnsPrivilege.MValue && (!s.stce || !s.mcounteren(1))
  val fpDenied      = Seq(fflags, frm, fcsr).map(a => io.address === a.U).reduce(_ || _) && s.fs === 0.U
  io.illegal := counterDenied || timerDenied || fpDenied
}
class AnsCsrSystemPermit extends Module {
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
  io.mretIllegal := io.privilege =/= AnsPrivilege.MValue
  io.sretIllegal   := io.privilege === AnsPrivilege.UValue || (io.privilege === AnsPrivilege.SValue && io.tsr)
  io.wfiIllegal    := io.privilege === AnsPrivilege.UValue || (io.privilege =/= AnsPrivilege.MValue && io.tw)
  io.sfenceIllegal := io.privilege === AnsPrivilege.UValue || (io.privilege === AnsPrivilege.SValue && io.tvm)
}
class AnsCsrPermit       extends Module {
  val io     = IO(new Bundle {
    val state      = Input(new AnsCsrPermitState)
    val addr       = Input(UInt(12.W))
    val op         = Input(FuOpType())
    val access     = Input(new AnsCsrAccessResult)
    val write      = Input(Bool())
    val illegal    = Output(Bool())
    val legalWrite = Output(Bool())
    val legalMret  = Output(Bool())
    val legalSret  = Output(Bool())
    val decode     = Output(new AnsCsrDecodeState)
  })
  val access = Module(new AnsCsrAccessPermit)
  val state  = Module(new AnsCsrStatePermit)
  val system = Module(new AnsCsrSystemPermit)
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
    CSROpType.isCsrAccess(io.op),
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
  io.legalMret                   := io.op === CSROpType.mret && !io.illegal
  io.legalSret                   := io.op === CSROpType.sret && !io.illegal
  io.decode                      := 0.U.asTypeOf(io.decode)
  io.decode.fsOff                := io.state.fs === 0.U
  io.decode.frmIllegal           := io.state.frm > 4.U
  io.decode.mretIllegal          := system.io.mretIllegal
  io.decode.sretIllegal          := system.io.sretIllegal
  io.decode.wfiIllegal           := system.io.wfiIllegal
  io.decode.wrsNtoIllegal        := true.B
  io.decode.sfenceVmaIllegal     := system.io.sfenceIllegal
  io.decode.cboZeroIllegal       := io.state.privilege =/= AnsPrivilege.MValue
  io.decode.cboCleanFlushIllegal := io.state.privilege =/= AnsPrivilege.MValue
  io.decode.cboInvalIllegal      := io.state.privilege =/= AnsPrivilege.MValue
}
