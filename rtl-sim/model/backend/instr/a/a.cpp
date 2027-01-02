/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/backend/bits.hpp"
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

enum class AmoOp { ADD, SWAP, XOR, OR, AND, MIN, MAX, MINU, MAXU };

ExecResult amo(ExecContext &ctx, const ROperands &op, unsigned size,
               AmoOp operation) {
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
  case AmoOp::ADD:
    result = loaded + src;
    break;
  case AmoOp::SWAP:
    result = src;
    break;
  case AmoOp::XOR:
    result = loaded ^ src;
    break;
  case AmoOp::OR:
    result = loaded | src;
    break;
  case AmoOp::AND:
    result = loaded & src;
    break;
  case AmoOp::MIN:
    result = signed_old < signed_src ? loaded : src;
    break;
  case AmoOp::MAX:
    result = signed_old > signed_src ? loaded : src;
    break;
  case AmoOp::MINU:
    result = loaded < src ? loaded : src;
    break;
  case AmoOp::MAXU:
    result = loaded > src ? loaded : src;
    break;
  }
  ctx.port.write_ram(pa, size, result);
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
  return amo(ctx, op, 4, AmoOp::ADD);
}
ExecResult exec_amoadd_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, AmoOp::ADD);
}
ExecResult exec_amoswap_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, AmoOp::SWAP);
}
ExecResult exec_amoswap_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, AmoOp::SWAP);
}
ExecResult exec_amoxor_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, AmoOp::XOR);
}
ExecResult exec_amoxor_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, AmoOp::XOR);
}
ExecResult exec_amoor_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, AmoOp::OR);
}
ExecResult exec_amoor_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, AmoOp::OR);
}
ExecResult exec_amoand_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, AmoOp::AND);
}
ExecResult exec_amoand_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, AmoOp::AND);
}
ExecResult exec_amomin_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, AmoOp::MIN);
}
ExecResult exec_amomin_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, AmoOp::MIN);
}
ExecResult exec_amomax_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, AmoOp::MAX);
}
ExecResult exec_amomax_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, AmoOp::MAX);
}
ExecResult exec_amominu_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, AmoOp::MINU);
}
ExecResult exec_amominu_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, AmoOp::MINU);
}
ExecResult exec_amomaxu_w(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 4, AmoOp::MAXU);
}
ExecResult exec_amomaxu_d(ExecContext &ctx, const ROperands &op) {
  return amo(ctx, op, 8, AmoOp::MAXU);
}

} // namespace backend
