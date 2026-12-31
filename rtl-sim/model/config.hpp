/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/dram/config.hpp"
#include "model/memory/config.hpp"

class OptionSet;

struct ModelConfig {
  MemoryConfig memory;
  DRAMConfig dram;

  void register_options(OptionSet &options);
};
