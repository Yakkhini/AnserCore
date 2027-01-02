/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstdint>

class OptionSet;

struct WatchdogConfig {
  uint32_t commit_timeout = 0;

  void register_options(OptionSet &options);
};

class Watchdog {
public:
  explicit Watchdog(const WatchdogConfig &config)
      : timeout(config.commit_timeout) {}

  // A tick may retire several instructions. Keep the last PC for diagnostics.
  void on_retire(uint64_t pc) {
    retired = true;
    last_pc = pc;
  }

  // Check completed post-reset cycles, including ticks with no backend call.
  void on_cycle_end(uint64_t cycle);
  bool timed_out() const { return expired; }
  void report_timeout(uint64_t cycle) const;

private:
  uint32_t timeout;
  bool retired = false;
  bool expired = false;
  uint64_t last_pc = 0;
  uint64_t last_retire_cycle = 0;
};
