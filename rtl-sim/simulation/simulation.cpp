/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "simulation/simulation.hpp"

#include "simulation/checkpoint.hpp"
#include "simulation/config.hpp"
#include "simulation/image.hpp"

#include <cstdint>
#include <cstdio>

Simulation::Simulation(const SimConfig &config, int argc, char **argv)
    : models(config.models), services(config.services), dpi(models),
      platform(config.platform_config(), argc, argv) {
  load_image(config.image_path, models.memory);
  models.uart.set_output([](uint8_t byte) {
    std::putchar(byte);
    std::fflush(stdout);
  });
}

int Simulation::run() {
  platform.reset();
  while (!has_error() && !has_finished())
    tick();
  return finish();
}

void Simulation::tick() {
  if (services.checkpoint_due())
    checkpoint();

  platform.tick();
  ++cycle;
}

void Simulation::checkpoint() {
  auto role = platform.checkpoint([this] { return services.checkpoint(); });
  if (role == CheckpointRole::REPLAY) {
    // The parent already printed these bytes. Keep the UART itself running.
    models.uart.set_output(nullptr);
    platform.open_waveform();
  }
}

bool Simulation::has_error() const {
  return platform.has_error() || dpi.has_error();
}

bool Simulation::has_finished() const {
  return platform.has_finished() || services.has_finished(cycle);
}

int Simulation::finish() {
  platform.finish();

  // A final block can turn a normal stop into a failure.
  bool failed = has_error();
  services.finish(failed, cycle);
  return failed;
}
