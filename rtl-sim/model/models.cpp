/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/models.hpp"

#ifdef CONFIG_SOFT_BACKEND
#include "model/mmu/params.hpp"
#endif

#include <cstddef>
#include <stdexcept>
#include <string>

namespace {

std::size_t ram_size(const MemoryConfig &config) {
  const auto bytes = config.size_bytes();
#ifdef CONFIG_SOFT_BACKEND
  // The SoC refills a whole I-cache line even for a single instruction.
  if (bytes % DRAMModel::LINE_BYTES)
    throw std::invalid_argument("--ram-size must be a multiple of " +
                                std::to_string(DRAMModel::LINE_BYTES) +
                                " bytes");
#endif
  return bytes;
}

} // namespace

void ModelConfig::register_options(OptionSet &options) {
  memory.register_options(options);
  dram.register_options(options);
}

Models::Models(const ModelConfig &config)
    : memory(ram_size(config.memory)), mmu(memory),
#ifdef CONFIG_SOFT_BACKEND
      backend({memory, mmu, clint, plic, uart}, PMAParams::RAM_BASE),
#endif
      dram(config.dram) {
}
