/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/watchdog/watchdog.hpp"

#include <cinttypes>
#include <cstdio>

#include "session/options.hpp"

namespace {
uint32_t commit_timeout = 0;
} // namespace

bool Watchdog::check_timeout(uint64_t cycle) {
  if (!timeout)
    return false;
  if (retired) {
    last_retire_cycle = cycle;
    retired = false;
    return false;
  }
  if (cycle - last_retire_cycle < timeout)
    return false;

  std::fprintf(stderr,
               "Watchdog: cycle %" PRIu64
               ": no instruction retired for %" PRIu32 " cycles",
               cycle, timeout);
  if (last_retire_cycle)
    std::fprintf(stderr,
                 " (last retirement: PC 0x%" PRIx64 " at cycle %" PRIu64 ")\n",
                 last_pc, last_retire_cycle);
  else
    std::fprintf(stderr, " (waiting for first retirement)\n");
  return true;
}

void register_watchdog_options(OptionSet &options) {
  options.add("commit-timeout", &commit_timeout,
              "fail after N cycles without retirement (default 0: disabled)");
}

Watchdog create_watchdog() { return Watchdog(commit_timeout); }
