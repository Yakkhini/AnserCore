/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "dpi_c/context.hpp"
#include "model/models.hpp"
#include "platform/platform.hpp"
#include "service/services.hpp"

#include <cstdint>
#include <optional>

struct SimConfig;

class Simulation {
public:
  Simulation(const SimConfig &config, int argc, char **argv);
  Simulation(const Simulation &) = delete;
  Simulation &operator=(const Simulation &) = delete;

  // Run once, from reset through RTL final blocks and service shutdown.
  int run();

private:
  void tick();
  void checkpoint();
  bool has_error() const;
  bool has_finished() const;
  int finish();

  Models models;
  Services services;
  DPIContext dpi;
  Platform platform;

  // Completed ticks since reset, inherited by each checkpoint.
  uint64_t cycle = 0;
  // Only the replay process has a target, in the same units as cycle.
  std::optional<uint64_t> replay_until;
};
