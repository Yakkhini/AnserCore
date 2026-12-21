/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstdint>

// Physical windows used by PMA checks and the software backend's MMIO path.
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
  static constexpr uint64_t RAM_BASE = 0x80000000;
};

struct MMUParams {
  static constexpr unsigned PA_BITS = 56;
  static constexpr unsigned PMP_ENTRIES = 16;
  // PMP grain G: minimum region size is 2^(G + 2) bytes.
  static constexpr unsigned PMP_GRANULE = 0;

  static_assert(PA_BITS > 12 && PA_BITS <= 56,
                "RV64 PA width must be between 13 and 56 bits");
  static_assert(PMP_ENTRIES == 0 || PMP_ENTRIES == 16 || PMP_ENTRIES == 64,
                "PMP requires 0, 16 or 64 entries");
  static constexpr unsigned PMP_ADDR_BITS = PA_BITS - 2;
  static_assert(PMP_GRANULE <= PMP_ADDR_BITS,
                "PMP grain exceeds the physical address space");
};
