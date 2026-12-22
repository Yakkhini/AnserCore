/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/bits.hpp"
#include "model/backend/instr/operands.hpp"

namespace backend {

constexpr uint8_t rd(uint32_t inst) { return bits(inst, 11, 7); }
constexpr uint8_t rs1(uint32_t inst) { return bits(inst, 19, 15); }
constexpr uint8_t rs2(uint32_t inst) { return bits(inst, 24, 20); }
constexpr uint8_t rm(uint32_t inst) { return bits(inst, 14, 12); }

constexpr bool decode_none(uint32_t, NoOperands &) { return true; }

constexpr bool decode_r(uint32_t inst, ROperands &op) {
  op = {rd(inst), rs1(inst), rs2(inst)};
  return true;
}

constexpr bool decode_unary(uint32_t inst, UnaryOperands &op) {
  op = {rd(inst), rs1(inst)};
  return true;
}

constexpr bool decode_i(uint32_t inst, IOperands &op) {
  op = {rd(inst), rs1(inst), sext(bits(inst, 31, 20), 12)};
  return true;
}

constexpr bool decode_shift(uint32_t inst, ShiftOperands &op) {
  op = {rd(inst), rs1(inst), static_cast<uint8_t>(bits(inst, 25, 20))};
  return true;
}

constexpr bool decode_shift_w(uint32_t inst, ShiftOperands &op) {
  op = {rd(inst), rs1(inst), rs2(inst)};
  return true;
}

constexpr bool decode_s(uint32_t inst, SOperands &op) {
  uint32_t imm = (bits(inst, 31, 25) << 5) | bits(inst, 11, 7);
  op = {rs1(inst), rs2(inst), sext(imm, 12)};
  return true;
}

constexpr bool decode_b(uint32_t inst, BOperands &op) {
  uint32_t imm = (bits(inst, 31, 31) << 12) | (bits(inst, 7, 7) << 11) |
                 (bits(inst, 30, 25) << 5) | (bits(inst, 11, 8) << 1);
  op = {rs1(inst), rs2(inst), sext(imm, 13)};
  return true;
}

constexpr bool decode_u(uint32_t inst, UOperands &op) {
  op = {rd(inst), sext(inst & 0xfffff000u, 32)};
  return true;
}

constexpr bool decode_j(uint32_t inst, JOperands &op) {
  uint32_t imm = (bits(inst, 31, 31) << 20) | (bits(inst, 19, 12) << 12) |
                 (bits(inst, 20, 20) << 11) | (bits(inst, 30, 21) << 1);
  op = {rd(inst), sext(imm, 21)};
  return true;
}

constexpr bool decode_csr_reg(uint32_t inst, CsrOperands &op) {
  op = {rd(inst), rs1(inst), static_cast<uint16_t>(inst >> 20), false};
  return true;
}

constexpr bool decode_csr_imm(uint32_t inst, CsrOperands &op) {
  op = {rd(inst), rs1(inst), static_cast<uint16_t>(inst >> 20), true};
  return true;
}

constexpr bool decode_fp_unary(uint32_t inst, FpUnaryOperands &op) {
  op = {rd(inst), rs1(inst), rm(inst)};
  return true;
}

constexpr bool decode_fp_binary(uint32_t inst, FpBinaryOperands &op) {
  op = {rd(inst), rs1(inst), rs2(inst), rm(inst)};
  return true;
}

constexpr bool decode_fp_fma(uint32_t inst, FpFmaOperands &op) {
  op = {rd(inst), rs1(inst), rs2(inst), static_cast<uint8_t>(inst >> 27),
        rm(inst)};
  return true;
}

} // namespace backend
