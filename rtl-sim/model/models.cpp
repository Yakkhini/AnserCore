/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/models.hpp"

void ModelConfig::register_options(OptionSet &options) {
  memory.register_options(options);
  dram.register_options(options);
}

Models::Models(const ModelConfig &config)
    : memory(config.memory.size_bytes()), mmu(memory),
#ifdef CONFIG_SOFT_BACKEND
      backend({memory, mmu, clint, plic, uart}, PMAParams::RAM_BASE),
#endif
      dram(create_dram(config.dram)) {
}
