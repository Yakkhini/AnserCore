/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "soc.hpp"

struct MMUParams {
  static constexpr unsigned PA_BITS = 56;
  static constexpr unsigned PMP_ENTRIES = DUTParams::PMP_ENTRIES;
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
