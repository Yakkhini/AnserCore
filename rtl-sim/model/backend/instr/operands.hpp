/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstdint>

namespace backend {

// Each type describes the operands consumed by a handler, regardless of
// instruction length. Register fields are indices, not sampled values.
struct NoOperands {};
struct ROperands {
  uint8_t rd, rs1, rs2;
};
struct UnaryOperands {
  uint8_t rd, rs1;
};
struct IOperands {
  uint8_t rd, rs1;
  uint64_t imm;
};
struct ShiftOperands {
  uint8_t rd, rs1, shamt;
};
struct SOperands {
  uint8_t rs1, rs2;
  uint64_t imm;
};
struct BOperands {
  uint8_t rs1, rs2;
  uint64_t imm;
};
struct UOperands {
  uint8_t rd;
  uint64_t imm;
};
struct JOperands {
  uint8_t rd;
  uint64_t imm;
};
struct CsrOperands {
  uint8_t rd, src;
  uint16_t addr;
  bool immediate;
};
struct FpUnaryOperands {
  uint8_t rd, rs1, rm;
};
struct FpBinaryOperands {
  uint8_t rd, rs1, rs2, rm;
};
struct FpFmaOperands {
  uint8_t rd, rs1, rs2, rs3, rm;
};

} // namespace backend
