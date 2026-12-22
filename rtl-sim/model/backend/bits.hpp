/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstdint>

namespace backend {

constexpr uint32_t bits(uint32_t value, unsigned hi, unsigned lo) {
  return (value >> lo) & (UINT32_MAX >> (31 - (hi - lo)));
}

// Truncate to width bits before extending to XLEN (1 <= width <= 64).
constexpr uint64_t sext(uint64_t value, unsigned width) {
  uint64_t sign = 1ull << (width - 1);
  value &= UINT64_MAX >> (64 - width);
  return (value ^ sign) - sign;
}

} // namespace backend
