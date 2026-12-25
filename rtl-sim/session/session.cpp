/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "session/session.hpp"

#include <cstdio>
#include <exception>
#include <stdexcept>

Session::Session(int argc, char **argv)
    : current_state(SessionState::NORMAL), services(), models(services.memory),
      dpi(services, models), sim_platform(create_platform(argc, argv)) {
  models.uart.set_output([](uint8_t byte) {
    std::putchar(byte);
    std::fflush(stdout);
  });
  if (!services.lightsss)
    sim_platform->open_waveform();
  sim_platform->reset();
#ifdef CONFIG_DIFFTEST_RVISS
  if (services.difftest && !dpi.failed() && !sim_platform->has_error() &&
      !services.difftest->initialized())
    throw std::runtime_error(
        "--difftest: no DUT reset observation from this top");
#endif
}

bool Session::checkpoint() {
  sim_platform->prepare_clone();
  auto role = services.lightsss->checkpoint();
  sim_platform->at_clone();
  if (role == CheckpointRole::REPLAY)
    sim_platform->open_waveform();
  return role != CheckpointRole::ERROR;
}

void Session::run() {
  auto *lightsss = services.lightsss.get();
  for (;;) {
    // A failing tick can also signal finish or reach the replay limit.
    if (dpi.failed() || sim_platform->has_error() ||
        services.watchdog.check_timeout(cycle)) {
      current_state = SessionState::ERROR;
      return;
    }
    if (sim_platform->has_finished() ||
        (lightsss && lightsss->replay_complete(cycle))) {
      current_state = SessionState::NORMAL;
      return;
    }
    if (lightsss && lightsss->checkpoint_due() && !checkpoint()) {
      current_state = SessionState::INTERNAL_ERROR;
      return;
    }
    sim_platform->tick();
    ++cycle;
  }
}

void Session::finish() {
  sim_platform->finish();
  if (current_state == SessionState::NORMAL &&
      (dpi.failed() || sim_platform->has_error()))
    current_state = SessionState::ERROR;
#ifdef CONFIG_DIFFTEST_RVISS
  // A replay cutoff is not a drained execution boundary.
  if (current_state == SessionState::NORMAL && sim_platform->has_finished() &&
      services.difftest) {
    try {
      services.difftest->finish();
    } catch (const std::exception &error) {
      std::fprintf(stderr, "%s\n", error.what());
      current_state = SessionState::ERROR;
    }
  }
#endif
  if (services.lightsss)
    services.lightsss->finish(current_state == SessionState::ERROR, cycle);
}
