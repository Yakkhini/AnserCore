/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/backend/encoding.hpp"
#include "model/backend/exec.hpp"

namespace backend {

ExecResult exec_wfi(ExecContext &ctx, const NoOperands &) {
  if (ctx.hart.priv == 0 ||
      (ctx.hart.priv != 3 && (ctx.hart.csr.mstatus & MSTATUS_TW) != 0)) {
    return exec_fault(EXC_ILLEGAL, ctx.inst);
  }
  // Local enables control wakeup even when global interrupts are masked.
  if (!(ctx.hart.mip() & ctx.hart.csr.mie))
    ctx.hart.wfi = WfiState::SLEEPING;
  return {};
}

ExecResult exec_sret(ExecContext &ctx, const NoOperands &) {
  HartState &hart = ctx.hart;
  if (hart.priv < 1 ||
      (hart.priv == 1 && (hart.csr.mstatus & MSTATUS_TSR) != 0)) {
    return exec_fault(EXC_ILLEGAL, ctx.inst);
  }
  uint64_t status = hart.csr.mstatus;
  unsigned previous = (status & MSTATUS_SPP) != 0 ? 1 : 0;
  if ((status & MSTATUS_SPIE) != 0) {
    status |= MSTATUS_SIE;
  } else {
    status &= ~MSTATUS_SIE;
  }
  status |= MSTATUS_SPIE;
  status &= ~(MSTATUS_SPP | MSTATUS_MPRV);
  hart.csr.mstatus = status;
  hart.priv = static_cast<unsigned char>(previous);
  ExecResult result;
  result.taken = true;
  result.target = hart.csr.sepc;
  result.flush = true;
  return result;
}

ExecResult exec_sfence_vma(ExecContext &ctx, const NoOperands &) {
  if (ctx.hart.priv < 1 ||
      (ctx.hart.priv == 1 && (ctx.hart.csr.mstatus & MSTATUS_TVM) != 0)) {
    return exec_fault(EXC_ILLEGAL, ctx.inst);
  }
  ExecResult result;
  result.flush = true;
  return result;
}

ExecResult exec_fence_i(ExecContext &, const NoOperands &) {
  ExecResult result;
  result.fencei = true;
  return result;
}

ExecResult exec_ecall(ExecContext &ctx, const NoOperands &) {
  uint64_t cause = EXC_ECALL_M;
  if (ctx.hart.priv == 0) {
    cause = EXC_ECALL_U;
  } else if (ctx.hart.priv == 1) {
    cause = EXC_ECALL_S;
  } else if (ctx.hart.priv != 3) {
    return exec_fault(EXC_ILLEGAL, ctx.inst);
  }
  return exec_fault(cause, 0);
}

ExecResult exec_ebreak(ExecContext &ctx, const NoOperands &) {
  return exec_fault(EXC_BREAKPOINT, ctx.hart.pc);
}

ExecResult exec_mret(ExecContext &ctx, const NoOperands &) {
  HartState &hart = ctx.hart;
  if (hart.priv != 3) {
    return exec_fault(EXC_ILLEGAL, ctx.inst);
  }
  uint64_t status = hart.csr.mstatus;
  unsigned previous = static_cast<unsigned>((status >> 11) & 3u);
  bool pie = (status & MSTATUS_MPIE) != 0;
  if (pie) {
    status |= MSTATUS_MIE;
  } else {
    status &= ~MSTATUS_MIE;
  }
  status |= MSTATUS_MPIE;
  status &= ~MSTATUS_MPP;
  if (previous != 3) {
    status &= ~MSTATUS_MPRV;
  }
  hart.csr.mstatus = status;
  hart.priv = static_cast<unsigned char>(previous);
  ExecResult result;
  result.taken = true;
  result.target = hart.csr.mepc;
  result.flush = true;
  return result;
}

} // namespace backend
