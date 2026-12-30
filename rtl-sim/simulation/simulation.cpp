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
      platform(config.platform_config(), argc, argv) {
  load_image(config.image_path, models.memory);
}

int Simulation::run() {
  start();
  run_cycles();
  return finish();
}

void Simulation::start() {
  models.uart.set_output([](uint8_t byte) {
    std::putchar(byte);
    std::fflush(stdout);
  });
  platform.start();
}

void Simulation::run_cycles() {
  try {
    while (!has_error() && !has_finished()) {
      checkpoint_if_due();
      platform.tick();
      ++cycle;
    }
  } catch (...) {
    // Host failures after reset still need RTL final blocks, but no replay.
    dpi.disable();
    platform.finish();
    throw;
  }
}

bool Simulation::has_error() const {
  return platform.has_error() || dpi.has_error();
}

bool Simulation::has_finished() const {
  return platform.has_finished() || services.has_finished(cycle);
}

void Simulation::checkpoint_if_due() {
  if (!services.checkpoint_due())
    return;

  platform.prepare_clone();
  CheckpointRole role;
  try {
    role = services.checkpoint();
  } catch (...) {
    platform.at_clone();
    throw;
  }
  platform.at_clone();
  if (role == CheckpointRole::REPLAY)
    begin_replay();
}

void Simulation::begin_replay() {
  // The parent already printed these bytes. Keep the UART itself running.
  models.uart.set_output(nullptr);
  platform.open_waveform();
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
