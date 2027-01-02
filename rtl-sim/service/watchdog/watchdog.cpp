/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/watchdog/watchdog.hpp"

#include <cinttypes>
#include <cstdio>

#include "simulation/options.hpp"

void Watchdog::on_cycle_end(uint64_t cycle) {
  if (retired) {
    last_retire_cycle = cycle;
    retired = false;
  }
  expired = timeout && cycle - last_retire_cycle >= timeout;
}

void Watchdog::report_timeout(uint64_t cycle) const {
  std::fprintf(stderr,
               "Watchdog: cycle %" PRIu64
               ": no instruction retired for %" PRIu32 " cycle%s",
               cycle, timeout, timeout == 1 ? "" : "s");
  if (last_retire_cycle)
    std::fprintf(stderr,
                 " (last retirement: PC 0x%" PRIx64 " at cycle %" PRIu64 ")\n",
                 last_pc, last_retire_cycle);
  else
    std::fprintf(stderr, " (waiting for first retirement)\n");
}

void WatchdogConfig::register_options(OptionSet &options) {
  options.add("commit-timeout", &commit_timeout,
              "fail after N cycles without retirement (default 0: disabled)");
}
