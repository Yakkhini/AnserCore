/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_SESSION_SESSION_HPP
#define SIM_SESSION_SESSION_HPP

#include <cstdint>
#include <memory>

#include "dpi_c/context.hpp"
#include "model/models.hpp"
#include "platform/platform.hpp"
#include "service/services.hpp"

enum class SessionState {
  RUNNING,
  NORMAL,
  ERROR,          // Simulation failure eligible for replay.
  INTERNAL_ERROR, // Simulator failure; finish without replay.
};

class Session {
public:
  explicit Session(int argc, char **argv);

  void run();
  void finish();
  SessionState state() const { return current_state; }

private:
  bool checkpoint();

  SessionState current_state;
  // Completed ticks since reset, inherited by each checkpoint.
  uint64_t cycle = 0;
  Services services;
  // Platform reset and teardown can invoke DPI while models are live.
  Models models;
  DPIContext dpi;
  std::unique_ptr<Platform> sim_platform;
};

#endif
