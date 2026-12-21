/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <autoconf.h>

#include <memory>

#ifdef CONFIG_SOFT_BACKEND
#include "model/backend/backend.hpp"
#include "model/backend/port.hpp"
#endif
#include "model/device/clint.hpp"
#include "model/device/plic.hpp"
#include "model/device/uart.hpp"
#include "model/dram/dram.hpp"
#include "model/mmu/mmu.hpp"

inline void register_model_options(OptionSet &options) {
  register_dram_options(options);
}

struct Models {
  explicit Models(MemoryService &memory)
      : mmu(memory),
#ifdef CONFIG_SOFT_BACKEND
        backend_port(memory, mmu, clint, plic, uart),
        backend(backend_port, PMAParams::RAM_BASE),
#endif
        dram(create_dram()) {
  }

  // The hart and its port refer to other members of this instance.
  Models(const Models &) = delete;
  Models &operator=(const Models &) = delete;

  SoftMMU mmu;
  SoftCLINT clint;
  SoftPLIC plic;
  SoftUART uart;
#ifdef CONFIG_SOFT_BACKEND
  backend::HartPort backend_port;
  SoftBackend backend;
#endif
  std::unique_ptr<DRAMModel> dram;
};
