/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/instr/formats.hpp"

namespace backend {

constexpr uint32_t bit(uint32_t inst, unsigned index) {
  return bits(inst, index, index);
}

// Compact register fields select registers 8..15.
constexpr uint8_t crs1(uint32_t inst) { return 8 + bits(inst, 9, 7); }
constexpr uint8_t crs2(uint32_t inst) { return 8 + bits(inst, 4, 2); }
constexpr uint8_t cr_rs2(uint32_t inst) { return bits(inst, 6, 2); }
constexpr uint8_t ci_imm(uint32_t inst) {
  return (bit(inst, 12) << 5) | bits(inst, 6, 2);
}

constexpr bool decode_ciw(uint32_t inst, IOperands &op) {
  uint32_t imm = (bits(inst, 12, 11) << 4) | (bits(inst, 10, 7) << 6) |
                 (bit(inst, 6) << 2) | (bit(inst, 5) << 3);
  op = {crs2(inst), 2, imm};
  return imm != 0;
}

constexpr uint32_t word_offset(uint32_t inst) {
  return (bits(inst, 12, 10) << 3) | (bit(inst, 6) << 2) | (bit(inst, 5) << 6);
}
constexpr uint32_t double_offset(uint32_t inst) {
  return (bits(inst, 12, 10) << 3) | (bits(inst, 6, 5) << 6);
}

constexpr bool decode_cl_w(uint32_t inst, IOperands &op) {
  op = {crs2(inst), crs1(inst), word_offset(inst)};
  return true;
}
constexpr bool decode_cl_d(uint32_t inst, IOperands &op) {
  op = {crs2(inst), crs1(inst), double_offset(inst)};
  return true;
}
constexpr bool decode_cs_w(uint32_t inst, SOperands &op) {
  op = {crs1(inst), crs2(inst), word_offset(inst)};
  return true;
}
constexpr bool decode_cs_d(uint32_t inst, SOperands &op) {
  op = {crs1(inst), crs2(inst), double_offset(inst)};
  return true;
}

// HINTs use the normal executors: writes to x0 and zero shifts preserve GPRs.
constexpr bool decode_ci(uint32_t inst, IOperands &op) {
  op = {rd(inst), rd(inst), sext(ci_imm(inst), 6)};
  return true;
}
constexpr bool decode_ci_addiw(uint32_t inst, IOperands &op) {
  return rd(inst) != 0 && decode_ci(inst, op);
}
constexpr bool decode_ci_li(uint32_t inst, IOperands &op) {
  op = {rd(inst), 0, sext(ci_imm(inst), 6)};
  return true;
}

constexpr bool decode_ci_addi16sp(uint32_t inst, IOperands &op) {
  uint32_t imm = (bit(inst, 12) << 9) | (bit(inst, 6) << 4) |
                 (bit(inst, 5) << 6) | (bits(inst, 4, 3) << 7) |
                 (bit(inst, 2) << 5);
  op = {2, 2, sext(imm, 10)};
  return imm != 0;
}
constexpr bool decode_ci_lui(uint32_t inst, UOperands &op) {
  op = {rd(inst), sext(ci_imm(inst), 6) << 12};
  return op.imm != 0;
}

constexpr bool decode_cb_shift(uint32_t inst, ShiftOperands &op) {
  op = {crs1(inst), crs1(inst), ci_imm(inst)};
  return true;
}
constexpr bool decode_cb_andi(uint32_t inst, IOperands &op) {
  op = {crs1(inst), crs1(inst), sext(ci_imm(inst), 6)};
  return true;
}
constexpr bool decode_ca(uint32_t inst, ROperands &op) {
  op = {crs1(inst), crs1(inst), crs2(inst)};
  return true;
}

constexpr bool decode_cj(uint32_t inst, JOperands &op) {
  uint32_t imm = (bit(inst, 12) << 11) | (bit(inst, 11) << 4) |
                 (bits(inst, 10, 9) << 8) | (bit(inst, 8) << 10) |
                 (bit(inst, 7) << 6) | (bit(inst, 6) << 7) |
                 (bits(inst, 5, 3) << 1) | (bit(inst, 2) << 5);
  op = {0, sext(imm, 12)};
  return true;
}
constexpr bool decode_cb(uint32_t inst, BOperands &op) {
  uint32_t imm = (bit(inst, 12) << 8) | (bits(inst, 11, 10) << 3) |
                 (bits(inst, 6, 5) << 6) | (bits(inst, 4, 3) << 1) |
                 (bit(inst, 2) << 5);
  op = {crs1(inst), 0, sext(imm, 9)};
  return true;
}

constexpr bool decode_ci_shift(uint32_t inst, ShiftOperands &op) {
  op = {rd(inst), rd(inst), ci_imm(inst)};
  return true;
}
constexpr bool decode_ci_lwsp(uint32_t inst, IOperands &op) {
  uint32_t imm =
      (bit(inst, 12) << 5) | (bits(inst, 6, 4) << 2) | (bits(inst, 3, 2) << 6);
  op = {rd(inst), 2, imm};
  return op.rd != 0;
}
constexpr bool decode_ci_fldsp(uint32_t inst, IOperands &op) {
  uint32_t imm =
      (bit(inst, 12) << 5) | (bits(inst, 6, 5) << 3) | (bits(inst, 4, 2) << 6);
  op = {rd(inst), 2, imm};
  return true;
}
constexpr bool decode_ci_ldsp(uint32_t inst, IOperands &op) {
  // Unlike FLDSP, the integer load reserves rd=0.
  return rd(inst) != 0 && decode_ci_fldsp(inst, op);
}

constexpr bool decode_cr_jump(uint32_t inst, IOperands &op) {
  op = {static_cast<uint8_t>(bit(inst, 12)), rd(inst), 0};
  return op.rs1 != 0;
}
constexpr bool decode_cr_mv(uint32_t inst, ROperands &op) {
  op = {rd(inst), 0, cr_rs2(inst)};
  return op.rs2 != 0;
}
constexpr bool decode_cr_add(uint32_t inst, ROperands &op) {
  op = {rd(inst), rd(inst), cr_rs2(inst)};
  return op.rs2 != 0;
}

constexpr bool decode_css_w(uint32_t inst, SOperands &op) {
  uint32_t imm = (bits(inst, 12, 9) << 2) | (bits(inst, 8, 7) << 6);
  op = {2, cr_rs2(inst), imm};
  return true;
}
constexpr bool decode_css_d(uint32_t inst, SOperands &op) {
  uint32_t imm = (bits(inst, 12, 10) << 3) | (bits(inst, 9, 7) << 6);
  op = {2, cr_rs2(inst), imm};
  return true;
}

} // namespace backend
