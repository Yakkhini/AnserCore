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

template <typename UInt> UInt sra(UInt value, unsigned shamt) {
  constexpr unsigned WIDTH = sizeof(UInt) * 8;
  if (shamt == 0)
    return value;
  UInt result = value >> shamt;
  if (value >> (WIDTH - 1))
    result |= ~UInt{0} << (WIDTH - shamt);
  return result;
}

ExecResult load_ext(ExecContext &ctx, const IOperands &op, unsigned size,
                    bool sign) {
  uint64_t raw = 0;
  uint64_t addr = ctx.read(op.rs1) + op.imm;
  ExecResult result = ctx.port.load(ctx.hart, addr, size, raw);
  if (result.fault)
    return result;
  if (sign)
    raw = sext(raw, size * 8);
  ctx.hart.gpr.write(op.rd, raw);
  return result;
}

ExecResult store_len(ExecContext &ctx, const SOperands &op, unsigned size) {
  uint64_t addr = ctx.read(op.rs1) + op.imm;
  return ctx.port.store(ctx.hart, addr, size, ctx.read(op.rs2));
}

ExecResult branch(ExecContext &ctx, const BOperands &op, bool taken) {
  uint64_t target = ctx.hart.pc + op.imm;
  if (taken && (target & 1ull) != 0) {
    return exec_fault(EXC_INST_MISALIGNED, target);
  }
  return exec_branch(taken, target);
}

} // namespace

ExecResult exec_lui(ExecContext &ctx, const UOperands &op) {
  return ctx.write_rd(op.rd, op.imm);
}

ExecResult exec_auipc(ExecContext &ctx, const UOperands &op) {
  return ctx.write_rd(op.rd, ctx.hart.pc + op.imm);
}

ExecResult exec_jal(ExecContext &ctx, const JOperands &op) {
  uint64_t target = ctx.hart.pc + op.imm;
  if ((target & 1ull) != 0) {
    return exec_fault(EXC_INST_MISALIGNED, target);
  }
  ctx.hart.gpr.write(op.rd, ctx.hart.pc + ctx.len);
  return exec_branch(true, target);
}

ExecResult exec_jalr(ExecContext &ctx, const IOperands &op) {
  uint64_t target = (ctx.read(op.rs1) + op.imm) & ~1ull;
  ctx.hart.gpr.write(op.rd, ctx.hart.pc + ctx.len);
  return exec_branch(true, target);
}

ExecResult exec_beq(ExecContext &ctx, const BOperands &op) {
  return branch(ctx, op, ctx.read(op.rs1) == ctx.read(op.rs2));
}
ExecResult exec_bne(ExecContext &ctx, const BOperands &op) {
  return branch(ctx, op, ctx.read(op.rs1) != ctx.read(op.rs2));
}
ExecResult exec_blt(ExecContext &ctx, const BOperands &op) {
  return branch(ctx, op,
                static_cast<int64_t>(ctx.read(op.rs1)) <
                    static_cast<int64_t>(ctx.read(op.rs2)));
}
ExecResult exec_bge(ExecContext &ctx, const BOperands &op) {
  return branch(ctx, op,
                static_cast<int64_t>(ctx.read(op.rs1)) >=
                    static_cast<int64_t>(ctx.read(op.rs2)));
}
ExecResult exec_bltu(ExecContext &ctx, const BOperands &op) {
  return branch(ctx, op, ctx.read(op.rs1) < ctx.read(op.rs2));
}
ExecResult exec_bgeu(ExecContext &ctx, const BOperands &op) {
  return branch(ctx, op, ctx.read(op.rs1) >= ctx.read(op.rs2));
}

ExecResult exec_lb(ExecContext &ctx, const IOperands &op) {
  return load_ext(ctx, op, 1, true);
}
ExecResult exec_lh(ExecContext &ctx, const IOperands &op) {
  return load_ext(ctx, op, 2, true);
}
ExecResult exec_lw(ExecContext &ctx, const IOperands &op) {
  return load_ext(ctx, op, 4, true);
}
ExecResult exec_ld(ExecContext &ctx, const IOperands &op) {
  return load_ext(ctx, op, 8, false);
}
ExecResult exec_lbu(ExecContext &ctx, const IOperands &op) {
  return load_ext(ctx, op, 1, false);
}
ExecResult exec_lhu(ExecContext &ctx, const IOperands &op) {
  return load_ext(ctx, op, 2, false);
}
ExecResult exec_lwu(ExecContext &ctx, const IOperands &op) {
  return load_ext(ctx, op, 4, false);
}

ExecResult exec_sb(ExecContext &ctx, const SOperands &op) {
  return store_len(ctx, op, 1);
}
ExecResult exec_sh(ExecContext &ctx, const SOperands &op) {
  return store_len(ctx, op, 2);
}
ExecResult exec_sw(ExecContext &ctx, const SOperands &op) {
  return store_len(ctx, op, 4);
}
ExecResult exec_sd(ExecContext &ctx, const SOperands &op) {
  return store_len(ctx, op, 8);
}

ExecResult exec_addi(ExecContext &ctx, const IOperands &op) {
  return ctx.write_rd(op.rd, ctx.read(op.rs1) + op.imm);
}
ExecResult exec_slti(ExecContext &ctx, const IOperands &op) {
  return ctx.write_rd(op.rd, static_cast<int64_t>(ctx.read(op.rs1)) <
                                 static_cast<int64_t>(op.imm));
}
ExecResult exec_sltiu(ExecContext &ctx, const IOperands &op) {
  return ctx.write_rd(op.rd, ctx.read(op.rs1) < op.imm);
}
ExecResult exec_xori(ExecContext &ctx, const IOperands &op) {
  return ctx.write_rd(op.rd, ctx.read(op.rs1) ^ op.imm);
}
ExecResult exec_ori(ExecContext &ctx, const IOperands &op) {
  return ctx.write_rd(op.rd, ctx.read(op.rs1) | op.imm);
}
ExecResult exec_andi(ExecContext &ctx, const IOperands &op) {
  return ctx.write_rd(op.rd, ctx.read(op.rs1) & op.imm);
}
ExecResult exec_addiw(ExecContext &ctx, const IOperands &op) {
  uint32_t result =
      static_cast<uint32_t>(ctx.read(op.rs1)) + static_cast<uint32_t>(op.imm);
  return ctx.write_rd(op.rd, sext(result, 32));
}
ExecResult exec_slli(ExecContext &ctx, const ShiftOperands &op) {
  return ctx.write_rd(op.rd, ctx.read(op.rs1) << op.shamt);
}
ExecResult exec_srli(ExecContext &ctx, const ShiftOperands &op) {
  return ctx.write_rd(op.rd, ctx.read(op.rs1) >> op.shamt);
}
ExecResult exec_srai(ExecContext &ctx, const ShiftOperands &op) {
  return ctx.write_rd(op.rd, sra(ctx.read(op.rs1), op.shamt));
}
ExecResult exec_slliw(ExecContext &ctx, const ShiftOperands &op) {
  uint32_t result = static_cast<uint32_t>(ctx.read(op.rs1)) << op.shamt;
  return ctx.write_rd(op.rd, sext(result, 32));
}
ExecResult exec_srliw(ExecContext &ctx, const ShiftOperands &op) {
  uint32_t result = static_cast<uint32_t>(ctx.read(op.rs1)) >> op.shamt;
  return ctx.write_rd(op.rd, sext(result, 32));
}
ExecResult exec_sraiw(ExecContext &ctx, const ShiftOperands &op) {
  uint32_t result = sra(static_cast<uint32_t>(ctx.read(op.rs1)), op.shamt);
  return ctx.write_rd(op.rd, sext(result, 32));
}

ExecResult exec_add(ExecContext &ctx, const ROperands &op) {
  return ctx.write_rd(op.rd, ctx.read(op.rs1) + ctx.read(op.rs2));
}
ExecResult exec_sub(ExecContext &ctx, const ROperands &op) {
  return ctx.write_rd(op.rd, ctx.read(op.rs1) - ctx.read(op.rs2));
}
ExecResult exec_sll(ExecContext &ctx, const ROperands &op) {
  unsigned shamt = static_cast<unsigned>(ctx.read(op.rs2)) & 0x3fu;
  return ctx.write_rd(op.rd, ctx.read(op.rs1) << shamt);
}
ExecResult exec_slt(ExecContext &ctx, const ROperands &op) {
  return ctx.write_rd(op.rd, static_cast<int64_t>(ctx.read(op.rs1)) <
                                 static_cast<int64_t>(ctx.read(op.rs2)));
}
ExecResult exec_sltu(ExecContext &ctx, const ROperands &op) {
  return ctx.write_rd(op.rd, ctx.read(op.rs1) < ctx.read(op.rs2));
}
ExecResult exec_xor(ExecContext &ctx, const ROperands &op) {
  return ctx.write_rd(op.rd, ctx.read(op.rs1) ^ ctx.read(op.rs2));
}
ExecResult exec_srl(ExecContext &ctx, const ROperands &op) {
  unsigned shamt = static_cast<unsigned>(ctx.read(op.rs2)) & 0x3fu;
  return ctx.write_rd(op.rd, ctx.read(op.rs1) >> shamt);
}
ExecResult exec_sra(ExecContext &ctx, const ROperands &op) {
  unsigned shamt = static_cast<unsigned>(ctx.read(op.rs2)) & 0x3fu;
  return ctx.write_rd(op.rd, sra(ctx.read(op.rs1), shamt));
}
ExecResult exec_or(ExecContext &ctx, const ROperands &op) {
  return ctx.write_rd(op.rd, ctx.read(op.rs1) | ctx.read(op.rs2));
}
ExecResult exec_and(ExecContext &ctx, const ROperands &op) {
  return ctx.write_rd(op.rd, ctx.read(op.rs1) & ctx.read(op.rs2));
}
ExecResult exec_addw(ExecContext &ctx, const ROperands &op) {
  uint32_t result = static_cast<uint32_t>(ctx.read(op.rs1)) +
                    static_cast<uint32_t>(ctx.read(op.rs2));
  return ctx.write_rd(op.rd, sext(result, 32));
}
ExecResult exec_subw(ExecContext &ctx, const ROperands &op) {
  uint32_t result = static_cast<uint32_t>(ctx.read(op.rs1)) -
                    static_cast<uint32_t>(ctx.read(op.rs2));
  return ctx.write_rd(op.rd, sext(result, 32));
}
ExecResult exec_sllw(ExecContext &ctx, const ROperands &op) {
  unsigned shamt = static_cast<unsigned>(ctx.read(op.rs2)) & 0x1fu;
  uint32_t result = static_cast<uint32_t>(ctx.read(op.rs1)) << shamt;
  return ctx.write_rd(op.rd, sext(result, 32));
}
ExecResult exec_srlw(ExecContext &ctx, const ROperands &op) {
  unsigned shamt = static_cast<unsigned>(ctx.read(op.rs2)) & 0x1fu;
  uint32_t result = static_cast<uint32_t>(ctx.read(op.rs1)) >> shamt;
  return ctx.write_rd(op.rd, sext(result, 32));
}
ExecResult exec_sraw(ExecContext &ctx, const ROperands &op) {
  unsigned shamt = static_cast<unsigned>(ctx.read(op.rs2)) & 0x1fu;
  uint32_t result = sra(static_cast<uint32_t>(ctx.read(op.rs1)), shamt);
  return ctx.write_rd(op.rd, sext(result, 32));
}

ExecResult exec_fence(ExecContext &, const NoOperands &) { return {}; }

} // namespace backend
