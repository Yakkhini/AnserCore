/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_SESSION_SESSION_H
#define SIM_SESSION_SESSION_H

#include <memory>
#include <vector>

#include "dpi_c/dpi.h"
#include "platform/platform.h"
#include "service/service.h"

enum class SessionState {
  RUNNING,
  NORMAL,
  ERROR,
};

class Session {
public:
  explicit Session(int argc, char **argv);

  void run();
  void finish();
  SessionState state() const { return current_state; }

private:
  SessionState current_state;
  std::vector<std::unique_ptr<SimService>> services;
  std::vector<std::unique_ptr<DPIModule>> dpi_modules;
  std::unique_ptr<Platform> sim_platform;
};

#endif
