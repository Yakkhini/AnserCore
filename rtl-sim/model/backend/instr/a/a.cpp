/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/backend/bits.hpp"
#include "model/backend/encoding.hpp"
#include "model/backend/exec.hpp"
#include "model/backend/port.hpp"

namespace backend {

namespace {

uint64_t mask_len(unsigned size) {
  return size == 8 ? ~0ull : (1ull << (size * 8)) - 1ull;
}

void reserve(HartState &hart, uint64_t addr, unsigned size) {
  hart.lr.valid = true;
  hart.lr.addr = addr;
  hart.lr.len = static_cast<uint8_t>(size);
}

bool reserved(const HartState &hart, uint64_t addr, unsigned size) {
  return hart.lr.valid && hart.lr.addr == addr && hart.lr.len == size;
}

ExecResult amo(ExecContext &ctx, const ROperands &op, unsigned size,
               int operation) {
  uint64_t addr = ctx.read(op.rs1);
  uint64_t src = ctx.read(op.rs2) & mask_len(size);
  ctx.hart.lr.valid = false;
  uint64_t pa = 0;
  ExecResult fault = ctx.port.atomic_address(ctx.hart, addr, size, true, pa);
  if (fault.fault)
    return fault;
  uint64_t loaded = ctx.port.read_ram(pa, size);
  int64_t signed_old = static_cast<int64_t>(sext(loaded, size * 8));
  int64_t signed_src = static_cast<int64_t>(sext(src, size * 8));
  uint64_t result = 0;
  switch (operation) {
  case 0:
    result = loaded + src;
    break;
  case 1:
    result = src;
    break;
  case 4:
    result = loaded ^ src;
    break;
  case 8:
    result = loaded | src;
    break;
  case 12:
    result = loaded & src;
    break;
  case 16:
    result = signed_old < signed_src ? loaded : src;
    break;
  case 20:
    result = signed_old > signed_src ? loaded : src;
    break;
  case 24:
    result = loaded < src ? loaded : src;
    break;
  case 28:
    result = loaded > src ? loaded : src;
    break;
  default:
    return exec_fault(EXC_ILLEGAL, ctx.inst);
  }
  ctx.port.write_ram(pa, size, result & mask_len(size));
  ctx.hart.gpr.write(op.rd, sext(loaded, size * 8));
  return fault;
}

ExecResult lr(ExecContext &ctx, const UnaryOperands &op, unsigned size) {
  uint64_t addr = ctx.read(op.rs1);
  uint64_t pa = 0;
  ExecResult fault = ctx.port.atomic_address(ctx.hart, addr, size, false, pa);
  if (fault.fault)
    return fault;
  uint64_t loaded = ctx.port.read_ram(pa, size);
  reserve(ctx.hart, pa, size);
  ctx.hart.gpr.write(op.rd, sext(loaded, size * 8));
  return fault;
}

ExecResult sc(ExecContext &ctx, const ROperands &op, unsigned size) {
  uint64_t addr = ctx.read(op.rs1);
  uint64_t pa = 0;
  ExecResult fault = ctx.port.atomic_address(ctx.hart, addr, size, true, pa);
  bool hit = !fault.fault && reserved(ctx.hart, pa, size);
  ctx.hart.lr.valid = false;
  if (fault.fault)
    return fault;
  if (hit)
    ctx.port.write_ram(pa, size, ctx.read(op.rs2));
  ctx.hart.gpr.write(op.rd, hit ? 0 : 1);
  return fault;
}

} // namespace

ExecResult exec_lr_w(ExecContext &ctx, const UnaryOperands &op) {
  return lr(ctx, op, 4);
}
ExecResult exec_lr_d(ExecContext &ctx, const UnaryOperands &op) {
  return lr(ctx, op, 8);
}
ExecResult exec_sc_w(ExecContext &ctx, const ROperands &op) {
  return sc(ctx, op, 4);
}
ExecResult exec_sc_d(ExecContext &ctx, const ROperands &op) {
  return sc(ctx, op, 8);
}
ExecResult exec_amoadd_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, 0);
}
ExecResult exec_amoadd_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, 0);
}
ExecResult exec_amoswap_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, 1);
}
ExecResult exec_amoswap_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, 1);
}
ExecResult exec_amoxor_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, 4);
}
ExecResult exec_amoxor_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, 4);
}
ExecResult exec_amoor_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, 8);
}
ExecResult exec_amoor_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, 8);
}
ExecResult exec_amoand_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, 12);
}
ExecResult exec_amoand_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, 12);
}
ExecResult exec_amomin_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, 16);
}
ExecResult exec_amomin_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, 16);
}
ExecResult exec_amomax_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, 20);
}
ExecResult exec_amomax_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, 20);
}
ExecResult exec_amominu_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, 24);
}
ExecResult exec_amominu_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, 24);
}
ExecResult exec_amomaxu_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, 28);
}
ExecResult exec_amomaxu_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, 28);
}

} // namespace backend
