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
#include "simulation/state.hpp"

#include <cstdint>
#include <memory>

struct SimConfig;

class Simulation {
public:
  Simulation(const SimConfig &config, int argc, char **argv);
  Simulation(const Simulation &) = delete;
  Simulation &operator=(const Simulation &) = delete;

  // Run once, from reset through RTL final blocks and service shutdown.
  int run();

private:
  void checkpoint();
  void finish();

  SimState state;
  Models models;
  Services services;
  // Platform construction and teardown may both invoke DPI.
  DPIContext dpi;
  std::unique_ptr<Platform> platform;

  // Completed ticks since reset, inherited by each checkpoint.
  uint64_t cycle = 0;
};
