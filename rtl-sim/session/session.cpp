/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "session/session.hpp"

Session::Session(int argc, char **argv)
    : current_state(SessionState::NORMAL), services(create_services()),
      dpi_modules(create_dpi_modules()),
      sim_platform(create_platform(argc, argv)) {}

void Session::run() {
  current_state = SessionState::RUNNING;
  while (!sim_platform->has_finished() &&
         current_state == SessionState::RUNNING) {
    sim_platform->tick();
    for (const std::unique_ptr<SimService> &service : services) {
      if (!service->on_rising_edge()) {
        current_state = SessionState::ERROR;
        return;
      }
    }
  }
  if (sim_platform->has_error()) {
    current_state = SessionState::ERROR;
  } else if (current_state == SessionState::RUNNING) {
    current_state = SessionState::NORMAL;
  }
}

void Session::finish() {
  sim_platform->finish();
  bool error = current_state == SessionState::ERROR;
  for (const std::unique_ptr<SimService> &service : services) {
    service->finish(error);
  }
  switch (current_state) {
  case SessionState::ERROR:
    break;
  case SessionState::NORMAL:
    break;
  case SessionState::RUNNING:
    break;
  }
}
