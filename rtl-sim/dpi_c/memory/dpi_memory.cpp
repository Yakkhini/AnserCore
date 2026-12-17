/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <cstdint>

#include "dpi_c/context.hpp"
#include "service/memory/memory.hpp"

extern "C" unsigned char memory_request(uint64_t offset, unsigned int id,
                                        unsigned char is_write) {
  return DPIContext::invoke(__func__, [&](DPIContext &dpi) {
    return dpi.memory.accept(offset, id, is_write);
  });
}

extern "C" void memory_write(uint64_t offset, uint64_t data,
                             unsigned char strobe) {
  DPIContext::invoke(__func__, [&](DPIContext &dpi) {
    dpi.memory.write_word(offset, data, strobe);
  });
}

extern "C" uint64_t memory_read(uint64_t offset) {
  return DPIContext::invoke(
      __func__, [&](DPIContext &dpi) { return dpi.memory.read_word(offset); });
}

extern "C" uint64_t memory_response(unsigned char is_write) {
  return DPIContext::invoke(__func__, [&](DPIContext &dpi) {
    return dpi.memory.take_response(is_write);
  });
}
