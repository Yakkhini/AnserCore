/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <autoconf.h>

#include <cstdint>

// Platform address windows shared by PMA checks and MMIO routing.
struct PMAParams {
  struct Window {
    uint64_t base;
    uint64_t size;

    constexpr bool contains(uint64_t addr, unsigned bytes) const {
      return bytes && bytes <= size && addr >= base &&
             addr - base <= size - bytes;
    }
  };

  static constexpr Window CLINT{0x02000000, 0x10000};
  static constexpr Window PLIC{0x0c000000, 0x4000000};
  static constexpr Window UART{0x10000000, 8};
  static constexpr Window MMIO[] = {CLINT, PLIC, UART};
  static constexpr uint64_t RAM_BASE = 0x80000000;
};

// Expected hart configuration, independent of the state observed at reset.
struct DUTParams {
  static constexpr uint64_t RESET_PC = PMAParams::RAM_BASE;
  static constexpr unsigned PMP_ENTRIES = 16;
#if defined(CONFIG_SOFT_BACKEND_SV57)
  static constexpr unsigned MAX_VA_BITS = 57;
#elif defined(CONFIG_SOFT_BACKEND_SV48)
  static constexpr unsigned MAX_VA_BITS = 48;
#else
  static constexpr unsigned MAX_VA_BITS = 39;
#endif
};
