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

struct SimConfig;

class Simulation {
public:
  Simulation(const SimConfig &config, int argc, char **argv);
  Simulation(const Simulation &) = delete;
  Simulation &operator=(const Simulation &) = delete;

  // Run once, from reset through RTL final blocks and service shutdown.
  int run();

private:
  void start();
  void run_cycles();
  bool has_error() const;
  bool has_finished() const;
  void checkpoint_if_due();
  void begin_replay();
  int finish();

  Models models;
  Services services;
  DPIContext dpi;
  Platform platform;

  // Completed ticks since reset, inherited by each checkpoint.
  uint64_t cycle = 0;
};
