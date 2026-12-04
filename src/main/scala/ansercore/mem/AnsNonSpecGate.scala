package ansercore.mem

import ansercore.backend.exu.{AnsExecKind, AnsExecRequest, AnsExecResult}
import chisel3._
import chisel3.util._
import ansercore.backend.Bundles._
import ansercore.backend.rename.AnsRenameRedirect
import ansercore.backend.issue.AnsIssueUtils

class AnsNonSpecId(val params: BundleParams) extends Bundle {
  val robIdx    = UInt(params.robIndexWidth.W)
  val robUopIdx = UInt(params.uop.uopIndexWidth.W)
}

/** request.fire grants one irreversible LSU transaction; done is its terminal acknowledgement. */
class AnsNonSpecGate(val params: BundleParams) extends Module {
  val io          = IO(new Bundle {
    val head    = Input(Valid(UInt(params.robIndexWidth.W)))
    val request = Flipped(Decoupled(new AnsNonSpecId(params)))
    val done    = Input(Valid(new AnsNonSpecId(params)))
    val flush   = Input(Valid(new AnsRenameRedirect(params)))
    val busy    = Output(Bool())
  })
  val busy        = RegInit(false.B)
  val owner       = Reg(new AnsNonSpecId(params))
  val grantedHead = RegInit(false.B)
  when(io.head.valid && io.head.bits =/= owner.robIdx)(grantedHead := false.B)
  // A terminal fault leaves the head unretired; its ROB index can be reused after flush.
  // Keep duplicate protection until that allocation is killed, not merely until done.
  when(!busy && grantedHead && AnsIssueUtils.needFlush(owner.robIdx, io.flush)) {
    grantedHead := false.B
  }
  io.request.ready := !busy && io.head.valid && io.request.bits.robIdx === io.head.bits &&
    !(grantedHead && owner.robIdx === io.head.bits)
  io.busy := busy
  when(io.request.fire) { busy := true.B; grantedHead := true.B; owner := io.request.bits }
  when(io.done.valid) {
    assert(busy && io.done.bits.asUInt === owner.asUInt, "unexpected non-speculative terminal response")
    busy := false.B
  }
  when(busy) {
    assert(!AnsIssueUtils.needFlush(owner.robIdx, io.flush), "redirect cannot cancel an irreversible transaction")
  }
}

class AnsMaintenanceResponse(val params: BundleParams) extends Bundle {
  val robUopIdx     = UInt(params.uop.uopIndexWidth.W)
  val robIdx        = UInt(params.robIndexWidth.W)
  val exceptionBits = UInt(params.exceptionBits.W)
  val trapValue     = UInt(params.xlen.W)
}

/** FENCE/TLB/cache services must acknowledge completion; a stub must not complete them speculatively. */
class AnsMaintenanceAdapter(val params: BundleParams) extends Module {
  val io        = IO(new Bundle {
    val head     = Input(Valid(UInt(params.robIndexWidth.W)))
    val in       = Flipped(Decoupled(new AnsExecRequest(params, AnsExecKind.fence)))
    val request  = Decoupled(new AnsExecRequest(params, AnsExecKind.fence))
    val response = Flipped(Decoupled(new AnsMaintenanceResponse(params)))
    val result   = Decoupled(new AnsExecResult(params, "control"))
  })
  val busy      = RegInit(false.B)
  val saved     = Reg(new AnsNonSpecId(params))
  val permitted = !busy && io.head.valid && io.in.bits.robIdx === io.head.bits
  io.request.valid               := io.in.valid && permitted
  io.request.bits                := io.in.bits
  io.in.ready                    := io.request.ready && permitted
  when(io.request.fire) { busy := true.B; saved.robIdx := io.in.bits.robIdx; saved.robUopIdx := io.in.bits.robUopIdx }
  io.result.valid                := busy && io.response.valid
  io.response.ready              := busy && io.result.ready
  io.result.bits                 := 0.U.asTypeOf(io.result.bits)
  io.result.bits.robIdx          := saved.robIdx
  io.result.bits.robUopIdx       := saved.robUopIdx
  io.result.bits.exceptionBits   := io.response.bits.exceptionBits
  io.result.bits.trapValue       := io.response.bits.trapValue
  io.result.bits.commitSelfFlush := !io.response.bits.exceptionBits.orR
  when(io.response.valid)(
    assert(
      busy && io.response.bits.robIdx === saved.robIdx && io.response.bits.robUopIdx === saved.robUopIdx,
      "unexpected maintenance response",
    )
  )
  when(io.result.fire)(busy := false.B)
}
