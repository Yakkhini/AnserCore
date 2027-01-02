/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/lightsss/config.hpp"
#include "service/watchdog/watchdog.hpp"

#include <cstdint>
#include <memory>
#include <optional>

class LightSSSService;
class OptionSet;

struct ServiceConfig {
  LightSSSConfig lightsss;
  WatchdogConfig watchdog;

  void register_options(OptionSet &options);
};

struct Services {
  explicit Services(const ServiceConfig &config);
  ~Services();
  Services(const Services &) = delete;
  Services &operator=(const Services &) = delete;
  Services(Services &&) = delete;
  Services &operator=(Services &&) = delete;

  // Report retirements in program order, then close every post-reset cycle.
  void on_retire(uint64_t pc) { watchdog.on_retire(pc); }
  void on_cycle_end(uint64_t cycle) { watchdog.on_cycle_end(cycle); }
  bool has_error() const { return watchdog.timed_out(); }

  // At cycle boundaries, starting at zero before the first post-reset tick.
  [[nodiscard]] bool checkpoint_due() const;
  // Only when a checkpoint is due and the platform is quiescent.
  // Returns the target cycle on replay, or no value in the original run.
  [[nodiscard]] std::optional<uint64_t> checkpoint();
  // Report the original failure and request replay before finish() waits.
  void on_failure(uint64_t cycle);
  void finish();

private:
  std::unique_ptr<LightSSSService> lightsss;
  Watchdog watchdog;
};
