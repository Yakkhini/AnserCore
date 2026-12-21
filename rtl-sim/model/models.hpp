/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <memory>

#include "model/device/clint.hpp"
#include "model/device/plic.hpp"
#include "model/device/uart.hpp"
#include "model/dram/dram.hpp"
#include "model/mmu/mmu.hpp"

inline void register_model_options(OptionSet &options) {
  register_dram_options(options);
}

struct Models {
  explicit Models(MemoryService &memory) : mmu(memory), dram(create_dram()) {}

  SoftMMU mmu;
  std::unique_ptr<DRAMModel> dram;
  SoftCLINT clint;
  SoftPLIC plic;
  SoftUART uart;
};
