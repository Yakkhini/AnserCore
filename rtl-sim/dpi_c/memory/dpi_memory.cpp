/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <cstdint>
#include <stdexcept>
#include <string>

#include "dpi_c/context.hpp"
#include "service/services.hpp"

// For both reads and writes, the RTL caller must supply an 8-byte-aligned
// offset from the start of RAM. Write strobe bit i enables byte offset + i.
extern "C" void memory_write(DpiLong offset, DpiLong data,
                             unsigned char strobe) {
  DPIContext::invoke(__func__, [&](DPIContext &dpi) {
    auto &memory = dpi.services.memory;
    if (strobe != 0xff) {
      uint64_t old_data;
      if (!memory.read(offset, sizeof(old_data), &old_data))
        throw std::out_of_range("RAM overrun at " + std::to_string(offset));
      uint64_t mask = 0;
      for (unsigned i = 0; i < sizeof(data); ++i) {
        if (strobe & (1u << i))
          mask |= 0xffull << (8 * i);
      }
      data = (old_data & ~mask) | (data & mask);
    }
    if (!memory.write(offset, sizeof(data), &data))
      throw std::out_of_range("RAM overrun at " + std::to_string(offset));
  });
}

extern "C" DpiLong memory_read(DpiLong offset) {
  return DPIContext::invoke(__func__, [&](DPIContext &dpi) {
    uint64_t data;
    if (!dpi.services.memory.read(offset, sizeof(data), &data))
      throw std::out_of_range("RAM overrun at " + std::to_string(offset));
    return data;
  });
}
