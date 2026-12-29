/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_SESSION_SESSION_HPP
#define SIM_SESSION_SESSION_HPP

#include <cstdint>

class Platform;
class SimState;
struct Services;

class Session {
public:
  Session(Platform &platform, Services &services, SimState &state);
  Session(const Session &) = delete;
  Session &operator=(const Session &) = delete;

  void run();
  void finish();

private:
  void checkpoint();

  Platform &platform;
  Services &services;
  SimState &state;
  // Completed ticks since reset, inherited by each checkpoint.
  uint64_t cycle = 0;
};

#endif
