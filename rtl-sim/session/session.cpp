/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "session/session.hpp"

#include "dpi_c/context.hpp"
#include "platform/platform.hpp"
#include "service/services.hpp"

Session::Session(Platform &platform, const DPIContext &dpi, Services &services)
    : platform(platform), dpi(dpi), services(services) {
  if (!services.defer_waveform())
    platform.open_waveform();
  platform.reset();
}

bool Session::checkpoint() {
  platform.prepare_clone();
  auto role = services.checkpoint();
  platform.at_clone();
  if (role == CheckpointRole::REPLAY)
    platform.open_waveform();
  return role != CheckpointRole::ERROR;
}

void Session::run() {
  current_state = SessionState::RUNNING;
  for (;;) {
    // A failing tick can also signal finish or reach the replay limit.
    if (dpi.failed() || platform.has_error()) {
      current_state = SessionState::ERROR;
      return;
    }
    auto action = services.on_cycle(cycle);
    if (platform.has_finished() || action == Services::Action::STOP) {
      current_state = SessionState::NORMAL;
      return;
    }
    if (action == Services::Action::CHECKPOINT && !checkpoint()) {
      current_state = SessionState::INTERNAL_ERROR;
      return;
    }
    platform.tick();
    ++cycle;
  }
}

void Session::finish() {
  platform.finish();
  if (current_state == SessionState::NORMAL &&
      (dpi.failed() || platform.has_error()))
    current_state = SessionState::ERROR;
  services.finish(current_state == SessionState::ERROR, cycle);
}
