/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <array>
#include <cstdint>
#include <optional>

namespace difftest {

struct CsrState {
  static constexpr unsigned PMP_ENTRIES = 16;

#define DIFFTEST_CSR(addr, name, mask) uint64_t name;
#include "service/difftest/csrs.def"
#undef DIFFTEST_CSR
  std::array<uint64_t, PMP_ENTRIES / 8> pmpcfg;
  std::array<uint64_t, PMP_ENTRIES> pmpaddr;

  // Architectural read values, including aliases. RV64 packs eight PMP
  // configuration bytes per even-numbered pmpcfg CSR.
  std::optional<uint64_t> get(uint16_t addr) const {
    switch (addr) {
#define DIFFTEST_CSR(addr, name, mask)                                         \
  case addr:                                                                   \
    return name;
#include "service/difftest/csrs.def"
#undef DIFFTEST_CSR
    case 0x3a0:
    case 0x3a2:
      return pmpcfg[(addr - 0x3a0) / 2];
    default:
      if (addr >= 0x3b0 && addr < 0x3b0 + pmpaddr.size())
        return pmpaddr[addr - 0x3b0];
      return std::nullopt;
    }
  }
};

} // namespace difftest
