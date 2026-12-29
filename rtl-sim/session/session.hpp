/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_SESSION_SESSION_HPP
#define SIM_SESSION_SESSION_HPP

#include <cstdint>

class DPIContext;
class Platform;
struct Services;

enum class SessionState {
  RUNNING,
  NORMAL,
  ERROR,          // Simulation failure eligible for replay.
  INTERNAL_ERROR, // Simulator failure; finish without replay.
};

class Session {
public:
  Session(Platform &platform, const DPIContext &dpi, Services &services);
  Session(const Session &) = delete;
  Session &operator=(const Session &) = delete;

  void run();
  void finish();
  SessionState state() const { return current_state; }

private:
  bool checkpoint();

  Platform &platform;
  const DPIContext &dpi;
  Services &services;
  SessionState current_state = SessionState::NORMAL;
  // Completed ticks since reset, inherited by each checkpoint.
  uint64_t cycle = 0;
};

#endif
