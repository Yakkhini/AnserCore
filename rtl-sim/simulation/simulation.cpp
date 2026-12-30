/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "simulation/simulation.hpp"

#include "simulation/config.hpp"
#include "simulation/image.hpp"

#include <cstdint>
#include <cstdio>

Simulation::Simulation(const SimConfig &config, int argc, char **argv)
    : models(config.models), services(config.services), dpi(models),
      platform(config.platform, argc, argv) {
  load_image(config.image_path, models.memory);
  models.uart.set_output([](uint8_t byte) {
    std::putchar(byte);
    std::fflush(stdout);
  });
}

bool Simulation::has_error() const {
  return platform.has_error() || dpi.has_error();
}

bool Simulation::has_finished() const {
  return platform.has_finished() || services.has_finished(cycle);
}

void Simulation::checkpoint() {
  platform.prepare_clone();
  CheckpointRole role;
  try {
    role = services.checkpoint();
  } catch (...) {
    // Run final blocks before propagating the host error without replay.
    platform.at_clone();
    dpi.disable();
    platform.finish();
    throw;
  }
  platform.at_clone();
  if (role == CheckpointRole::REPLAY)
    platform.open_waveform();
}

int Simulation::run() {
  if (!services.defer_waveform())
    platform.open_waveform();
  platform.reset();

  while (!has_error() && !has_finished()) {
    if (services.checkpoint_due())
      checkpoint();
    platform.tick();
    ++cycle;
  }

  return finish();
}

int Simulation::finish() {
  if (platform.has_error())
    dpi.disable();
  platform.finish();
  dpi.rethrow_host_error();

  // A final block can turn a normal stop into a failure.
  bool failed = has_error();
  services.finish(failed, cycle);
  return failed;
}
