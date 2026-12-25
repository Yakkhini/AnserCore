/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <array>
#include <cstdint>

// Keep the actual device response, including rejected accesses, for observers.
struct DataAccess {
  enum class Kind { NONE, STORE, MMIO_READ, MMIO_WRITE };

  Kind kind = Kind::NONE;
  uint64_t address = 0; // Physical byte address.
  unsigned bytes = 0;
  uint64_t data = 0; // Only the low 'bytes' bytes are significant.
  bool success = false;
};

// One MMIO transfer or up to two RAM fragments in virtual address order.
using DataAccesses = std::array<DataAccess, 2>;
