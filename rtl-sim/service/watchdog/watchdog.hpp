/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstdint>

class OptionSet;

class Watchdog {
public:
  explicit Watchdog(uint32_t timeout) : timeout(timeout) {}

  // A tick may retire several instructions. Keep the last PC for diagnostics.
  void on_retire(uint64_t pc) {
    retired = true;
    last_pc = pc;
  }

  // Check completed post-reset cycles, including ticks with no backend call.
  [[nodiscard]] bool check_timeout(uint64_t cycle);

private:
  uint32_t timeout;
  bool retired = false;
  uint64_t last_pc = 0;
  uint64_t last_retire_cycle = 0;
};

void register_watchdog_options(OptionSet &options);
Watchdog create_watchdog();
