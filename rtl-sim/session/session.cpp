/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "session/session.hpp"

Session::Session(int argc, char **argv)
    : current_state(SessionState::NORMAL), services(), models(services.memory),
      dpi(services.memory, models), sim_platform(create_platform(argc, argv)) {}

void Session::run() {
  current_state = SessionState::RUNNING;
  while (!dpi.failed() && !sim_platform->has_finished() &&
         current_state == SessionState::RUNNING) {
    sim_platform->tick();
    if (dpi.failed())
      break;
    if (services.lightsss && !services.lightsss->on_rising_edge()) {
      current_state = SessionState::ERROR;
      return;
    }
  }
  if (dpi.failed() || sim_platform->has_error()) {
    current_state = SessionState::ERROR;
  } else if (current_state == SessionState::RUNNING) {
    current_state = SessionState::NORMAL;
  }
}

void Session::finish() {
  sim_platform->finish();
  if (dpi.failed())
    current_state = SessionState::ERROR;
  if (services.lightsss)
    services.lightsss->finish(current_state == SessionState::ERROR);
}
