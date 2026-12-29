/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "simulation/simulation.hpp"

#include "service/image/image.hpp"
#include "simulation/config.hpp"

#include <cstdio>

namespace {

// Prepare the models before any service observes their initial state.
Services prepare_environment(const ServiceConfig &config, Models &models,
                             SimState &state) {
  load_image(config.image, models.memory);
  models.uart.set_output([](uint8_t byte) {
    std::putchar(byte);
    std::fflush(stdout);
  });
  return Services(config, state);
}

} // namespace

Simulation::Simulation(const SimConfig &config, int argc, char **argv)
    : models(config.models),
      services(prepare_environment(config.services, models, state)),
      dpi(models, state),
      platform(create_platform(config.platform, argc, argv)) {}

void Simulation::checkpoint() {
  platform->prepare_clone();
  bool replay = false;
  try {
    replay = services.checkpoint() == CheckpointRole::REPLAY;
  } catch (...) {
    // Resume the platform and run RTL final blocks before reporting the error.
    state.defer_error();
  }
  platform->at_clone();
  if (replay)
    platform->open_waveform();
}

int Simulation::run() {
  if (!services.defer_waveform())
    platform->open_waveform();
  platform->reset();

  for (;;) {
    if (platform->has_error())
      state.fail();
    else if (platform->has_finished())
      state.request_stop();

    services.on_cycle(cycle);
    if (!state.running())
      break;

    if (services.checkpoint_due()) {
      checkpoint();
      if (!state.running())
        break;
    }
    platform->tick();
    ++cycle;
  }

  finish();
  return state.failed();
}

void Simulation::finish() {
  platform->finish();
  state.rethrow_error();
  if (platform->has_error())
    state.fail();
  services.finish(cycle);
}
