/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <ansercore/autoconf.h>

#ifdef CONFIG_SOFT_BACKEND
#include "model/backend/backend.hpp"
#endif
#include "model/device/clint.hpp"
#include "model/device/plic.hpp"
#include "model/device/uart.hpp"
#include "model/dram/config.hpp"
#include "model/dram/dram.hpp"
#include "model/memory/config.hpp"
#include "model/memory/memory.hpp"
#include "model/mmu/mmu.hpp"

class OptionSet;

struct ModelConfig {
  MemoryConfig memory;
  DRAMConfig dram;

  void register_options(OptionSet &options);
};

struct Models {
  explicit Models(const ModelConfig &config);

  // The MMU and backend borrow models owned by this instance.
  Models(const Models &) = delete;
  Models &operator=(const Models &) = delete;

  Memory memory;
  SoftMMU mmu;
  SoftCLINT clint;
  SoftPLIC plic;
  SoftUART uart;
#ifdef CONFIG_SOFT_BACKEND
  SoftBackend backend;
#endif
  DRAMModel dram;
};
