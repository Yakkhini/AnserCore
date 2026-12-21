/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/backend/bits.hpp"
#include "model/backend/exec.hpp"

namespace backend {

ExecResult exec_mul(ExecContext &ctx, const ROperands &op) {
  return ctx.write_rd(op.rd, ctx.read(op.rs1) * ctx.read(op.rs2));
}

ExecResult exec_mulh(ExecContext &ctx, const ROperands &op) {
  __int128 product =
      static_cast<__int128>(static_cast<int64_t>(ctx.read(op.rs1))) *
      static_cast<__int128>(static_cast<int64_t>(ctx.read(op.rs2)));
  return ctx.write_rd(op.rd, static_cast<uint64_t>(product >> 64));
}

ExecResult exec_mulhu(ExecContext &ctx, const ROperands &op) {
  unsigned __int128 product = static_cast<unsigned __int128>(ctx.read(op.rs1)) *
                              static_cast<unsigned __int128>(ctx.read(op.rs2));
  return ctx.write_rd(op.rd, static_cast<uint64_t>(product >> 64));
}

ExecResult exec_mulhsu(ExecContext &ctx, const ROperands &op) {
  __int128 product =
      static_cast<__int128>(static_cast<int64_t>(ctx.read(op.rs1))) *
      static_cast<__int128>(static_cast<unsigned __int128>(ctx.read(op.rs2)));
  return ctx.write_rd(op.rd, static_cast<uint64_t>(product >> 64));
}

ExecResult exec_mulw(ExecContext &ctx, const ROperands &op) {
  uint32_t product = static_cast<uint32_t>(ctx.read(op.rs1)) *
                     static_cast<uint32_t>(ctx.read(op.rs2));
  return ctx.write_rd(op.rd, sext(product, 32));
}

ExecResult exec_div(ExecContext &ctx, const ROperands &op) {
  int64_t lhs = static_cast<int64_t>(ctx.read(op.rs1));
  int64_t rhs = static_cast<int64_t>(ctx.read(op.rs2));
  if (rhs == 0) {
    return ctx.write_rd(op.rd, ~0ull);
  }
  if (lhs == static_cast<int64_t>(1ull << 63) && rhs == -1) {
    return ctx.write_rd(op.rd, static_cast<uint64_t>(lhs));
  }
  return ctx.write_rd(op.rd, static_cast<uint64_t>(lhs / rhs));
}

ExecResult exec_divu(ExecContext &ctx, const ROperands &op) {
  uint64_t lhs = ctx.read(op.rs1);
  uint64_t rhs = ctx.read(op.rs2);
  return ctx.write_rd(op.rd, rhs == 0 ? ~0ull : lhs / rhs);
}

ExecResult exec_rem(ExecContext &ctx, const ROperands &op) {
  int64_t lhs = static_cast<int64_t>(ctx.read(op.rs1));
  int64_t rhs = static_cast<int64_t>(ctx.read(op.rs2));
  if (rhs == 0) {
    return ctx.write_rd(op.rd, static_cast<uint64_t>(lhs));
  }
  if (lhs == static_cast<int64_t>(1ull << 63) && rhs == -1) {
    return ctx.write_rd(op.rd, 0);
  }
  return ctx.write_rd(op.rd, static_cast<uint64_t>(lhs % rhs));
}

ExecResult exec_remu(ExecContext &ctx, const ROperands &op) {
  uint64_t lhs = ctx.read(op.rs1);
  uint64_t rhs = ctx.read(op.rs2);
  return ctx.write_rd(op.rd, rhs == 0 ? lhs : lhs % rhs);
}

ExecResult exec_divw(ExecContext &ctx, const ROperands &op) {
  int32_t lhs = static_cast<int32_t>(ctx.read(op.rs1));
  int32_t rhs = static_cast<int32_t>(ctx.read(op.rs2));
  if (rhs == 0) {
    return ctx.write_rd(op.rd, ~0ull);
  }
  if (lhs == static_cast<int32_t>(0x80000000u) && rhs == -1) {
    return ctx.write_rd(op.rd, sext(static_cast<uint32_t>(lhs), 32));
  }
  return ctx.write_rd(op.rd, sext(static_cast<uint32_t>(lhs / rhs), 32));
}

ExecResult exec_divuw(ExecContext &ctx, const ROperands &op) {
  uint32_t lhs = static_cast<uint32_t>(ctx.read(op.rs1));
  uint32_t rhs = static_cast<uint32_t>(ctx.read(op.rs2));
  uint32_t result = rhs == 0 ? 0xffffffffu : lhs / rhs;
  return ctx.write_rd(op.rd, sext(result, 32));
}

ExecResult exec_remw(ExecContext &ctx, const ROperands &op) {
  int32_t lhs = static_cast<int32_t>(ctx.read(op.rs1));
  int32_t rhs = static_cast<int32_t>(ctx.read(op.rs2));
  if (rhs == 0) {
    return ctx.write_rd(op.rd, sext(static_cast<uint32_t>(lhs), 32));
  }
  if (lhs == static_cast<int32_t>(0x80000000u) && rhs == -1) {
    return ctx.write_rd(op.rd, 0);
  }
  return ctx.write_rd(op.rd, sext(static_cast<uint32_t>(lhs % rhs), 32));
}

ExecResult exec_remuw(ExecContext &ctx, const ROperands &op) {
  uint32_t lhs = static_cast<uint32_t>(ctx.read(op.rs1));
  uint32_t rhs = static_cast<uint32_t>(ctx.read(op.rs2));
  uint32_t result = rhs == 0 ? lhs : lhs % rhs;
  return ctx.write_rd(op.rd, sext(result, 32));
}

} // namespace backend
