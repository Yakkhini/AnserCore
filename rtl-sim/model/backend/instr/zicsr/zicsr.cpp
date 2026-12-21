/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/backend/csr/csr.hpp"
#include "model/backend/encoding.hpp"
#include "model/backend/exec.hpp"

namespace backend {

namespace {

ExecResult execute_csr(ExecContext &ctx, const CsrOperands &operands,
                       CsrOp op) {
  unsigned addr = operands.addr;
  // The encoded register number, not its contents, suppresses an access.
  if (op == CsrOp::SWAP && !operands.rd)
    op = CsrOp::WRITE;
  else if (op != CsrOp::SWAP && !operands.src)
    op = CsrOp::READ;

  uint64_t src = operands.immediate ? operands.src : ctx.read(operands.src);
  uint64_t old = 0;
  if (!csr_access(ctx.hart, addr, op, src, old))
    return exec_fault(EXC_ILLEGAL, ctx.inst);
  ctx.hart.gpr.write(operands.rd, old);

  ExecResult result;
  if (op != CsrOp::READ) {
    result.flush =
        addr >= CSR_PMPCFG0 && addr < CSR_PMPADDR0 + MMUParams::PMP_ENTRIES;
    result.wrote_cycle = addr == CSR_MCYCLE;
    result.wrote_instret = addr == CSR_MINSTRET;
  }
  return result;
}

} // namespace

ExecResult exec_csrrw(ExecContext &ctx, const CsrOperands &op) {
  return execute_csr(ctx, op, CsrOp::SWAP);
}
ExecResult exec_csrrs(ExecContext &ctx, const CsrOperands &op) {
  return execute_csr(ctx, op, CsrOp::SET);
}
ExecResult exec_csrrc(ExecContext &ctx, const CsrOperands &op) {
  return execute_csr(ctx, op, CsrOp::CLEAR);
}

} // namespace backend
