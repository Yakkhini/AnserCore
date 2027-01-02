/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "simulation/simulation.hpp"

#include "simulation/config.hpp"
#include "simulation/image.hpp"

#include <cinttypes>
#include <cstdint>
#include <cstdio>

Simulation::Simulation(const SimConfig &config, int argc, char **argv)
    : models(config.models), services(config.services), dpi(models, services),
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
  if (!replay_until && services.checkpoint_due())
    checkpoint();

  platform.tick();
  ++cycle;
  services.on_cycle_end(cycle);
}

void Simulation::checkpoint() {
  platform.checkpoint([this] { replay_until = services.checkpoint(); });
  if (replay_until) {
    // The parent already printed these bytes. Keep the UART itself running.
    models.uart.set_output(nullptr);
    platform.open_waveform();
    std::fprintf(stderr,
                 "Simulation: replay started at cycle %" PRIu64
                 " (target %" PRIu64 ")\n",
                 cycle, *replay_until);
  }
}

bool Simulation::has_error() const {
  return platform.has_error() || dpi.has_error() || services.has_error();
}

bool Simulation::has_finished() const {
  return platform.has_finished() || (replay_until && cycle >= *replay_until);
}

int Simulation::finish() {
  platform.finish();

  // A final block can turn a normal stop into a failure.
  const bool FAILED = has_error();
  if (FAILED && !replay_until)
    services.on_failure(cycle);

  services.finish();
  return FAILED;
}
