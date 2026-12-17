/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "session/session.hpp"

#include "service/memory/memory.hpp"

Session::Session(int argc, char **argv)
    : current_state(SessionState::NORMAL), services(create_services()),
      models(*current_memory()), dpi(models),
      sim_platform(create_platform(argc, argv)) {}

void Session::run() {
  current_state = SessionState::RUNNING;
  while (!dpi.failed() && !sim_platform->has_finished() &&
         current_state == SessionState::RUNNING) {
    sim_platform->tick();
    if (dpi.failed())
      break;
    for (auto &service : services) {
      if (!service->on_rising_edge()) {
        current_state = SessionState::ERROR;
        return;
      }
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
  for (auto &service : services)
    service->finish(current_state == SessionState::ERROR);
}
