/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <cstdint>
#include <stdexcept>
#include <string>

#include "dpi_c/context.hpp"
#include "model/dram/dram.hpp"
#include "model/models.hpp"

extern "C" void dram_tick() {
  DPIContext::invoke(__func__,
                     [&](DPIContext &dpi) { dpi.models.dram.tick(); });
}

// Preserve the RTL memory port ABI: offsets are RAM-relative byte addresses.
extern "C" unsigned char memory_request(DpiLong offset, unsigned int id,
                                        unsigned char is_write) {
  return DPIContext::invoke(__func__, [&](DPIContext &dpi) {
    if (offset % CONFIG_CACHELINE_BYTES)
      throw std::invalid_argument(
          "unaligned " + std::to_string(CONFIG_CACHELINE_BYTES) +
          "-byte request at offset " + std::to_string(offset));
    if (!dpi.models.memory.contains(offset, CONFIG_CACHELINE_BYTES))
      throw std::out_of_range("request outside RAM at offset " +
                              std::to_string(offset));
    return dpi.models.dram.request(offset, is_write != 0, id);
  });
}

extern "C" DpiLong memory_response(unsigned char is_write) {
  return DPIContext::invoke(__func__, [&](DPIContext &dpi) -> uint64_t {
    uint32_t id = 0;
    if (!dpi.models.dram.complete(is_write != 0, &id))
      return 0;
    // Bit 32 distinguishes a completion for ID zero from an empty queue.
    return (1ull << 32) | id;
  });
}
