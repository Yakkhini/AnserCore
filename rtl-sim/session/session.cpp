/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "session/session.hpp"

#include "platform/platform.hpp"
#include "service/services.hpp"
#include "session/state.hpp"

Session::Session(Platform &platform, Services &services, SimState &state)
    : platform(platform), services(services), state(state) {
  if (!services.defer_waveform())
    platform.open_waveform();
  platform.reset();
}

void Session::checkpoint() {
  platform.prepare_clone();
  bool replay = false;
  try {
    replay = services.checkpoint() == CheckpointRole::REPLAY;
  } catch (...) {
    // Resume the platform and run RTL final blocks before reporting the error.
    state.defer_error();
  }
  platform.at_clone();
  if (replay)
    platform.open_waveform();
}

void Session::run() {
  for (;;) {
    if (platform.has_error())
      state.fail();
    else if (platform.has_finished())
      state.request_stop();

    services.on_cycle(cycle);
    if (!state.running())
      return;

    if (services.checkpoint_due()) {
      checkpoint();
      if (!state.running())
        return;
    }
    platform.tick();
    ++cycle;
  }
}

void Session::finish() {
  platform.finish();
  state.rethrow_error();
  if (platform.has_error())
    state.fail();
  services.finish(cycle);
}
