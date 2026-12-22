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
  // The encoded register number, not its contents, suppresses an access.
  if (op == CsrOp::SWAP && !operands.rd)
    op = CsrOp::WRITE;
  else if (op != CsrOp::SWAP && !operands.src)
    op = CsrOp::READ;

  uint64_t src = operands.immediate ? operands.src : ctx.read(operands.src);
  ExecResult result;
  auto old = csr_access(ctx.hart, operands.addr, op, src, result);
  if (!old)
    return exec_fault(EXC_ILLEGAL, ctx.inst);
  ctx.hart.gpr.write(operands.rd, *old);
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
