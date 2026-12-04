package ansercore.backend.exu.csr

import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._

class AnsCsrPermit extends Module {
  val io            = IO(new Bundle {
    val state   = Input(new AnsCsrState)
    val addr    = Input(UInt(12.W))
    val op      = Input(FuOpType())
    val known   = Input(Bool())
    val write   = Input(Bool())
    val illegal = Output(Bool())
    val decode  = Output(new AnsCsrDecodeState)
  })
  val s             = io.state
  val mretIllegal   = s.privilege =/= 3.U
  val sretIllegal   = s.privilege === 0.U || (s.privilege === 1.U && s.mstatus(22))
  val wfiIllegal    = s.privilege === 0.U || (s.privilege =/= 3.U && s.mstatus(21))
  val counter       = io.addr === "hc00".U || io.addr === "hc01".U || io.addr === "hc02".U
  val counterIndex  = io.addr(1, 0)
  val counterDenied = counter && s.privilege =/= 3.U &&
    (!s.mcounteren(3, 0)(counterIndex) || (s.privilege === 0.U && !s.scounteren(3, 0)(counterIndex)))
  val timerDenied   = io.addr === "h14d".U && s.privilege =/= 3.U && (!s.menvcfg(63) || !s.mcounteren(1))
  val fpDenied      = io.addr >= 1.U && io.addr <= 3.U && s.mstatus(14, 13) === 0.U
  val accessIllegal = !io.known || s.privilege < io.addr(9, 8) ||
    (io.write && io.addr(11, 10) === 3.U) || counterDenied || timerDenied || fpDenied
  io.illegal                     := Mux(
    CSROpType.isCsrAccess(io.op),
    accessIllegal,
    MuxLookup(io.op, true.B)(
      Seq(
        CSROpType.ecall  -> false.B,
        CSROpType.ebreak -> false.B,
        CSROpType.mret   -> mretIllegal,
        CSROpType.sret   -> sretIllegal,
        CSROpType.wfi    -> wfiIllegal,
      )
    ),
  )
  io.decode                      := 0.U.asTypeOf(io.decode)
  io.decode.fsOff                := s.mstatus(14, 13) === 0.U
  io.decode.frmIllegal           := s.fcsr(7, 5) > 4.U
  io.decode.mretIllegal          := mretIllegal
  io.decode.sretIllegal          := sretIllegal
  io.decode.wfiIllegal           := wfiIllegal
  io.decode.wrsNtoIllegal        := true.B
  io.decode.sfenceVmaIllegal     := s.privilege === 0.U || (s.privilege === 1.U && s.mstatus(20))
  io.decode.cboZeroIllegal       := s.privilege =/= 3.U
  io.decode.cboCleanFlushIllegal := s.privilege =/= 3.U
  io.decode.cboInvalIllegal      := s.privilege =/= 3.U
}
