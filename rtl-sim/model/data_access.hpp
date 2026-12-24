/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstdint>

// A single RV64GC step can perform at most one RAM write or MMIO transfer.
// Keep the actual device response, including rejected accesses, for observers.
struct DataAccess {
  enum class Kind { NONE, STORE, MMIO_READ, MMIO_WRITE };

  Kind kind = Kind::NONE;
  uint64_t address = 0; // Physical byte address.
  unsigned bytes = 0;
  uint64_t data = 0; // Only the low 'bytes' bytes are significant.
  bool success = false;
};
