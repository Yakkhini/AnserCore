/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/models.hpp"

#include <cstddef>

namespace {

std::size_t ram_size(const MemoryConfig &config) {
  const auto BYTES = config.size_bytes();
  SoftMMU::validate_ram_window(BYTES);
  return BYTES;
}

} // namespace

void ModelConfig::register_options(OptionSet &options) {
  memory.register_options(options);
  dram.register_options(options);
}

Models::Models(const ModelConfig &config)
    : memory(ram_size(config.memory)), mmu(memory),
#ifdef CONFIG_SOFT_BACKEND
      backend({memory, mmu, clint, plic, uart}, CONFIG_SOC_RESET_PC),
#endif
      dram(config.dram) {
}
