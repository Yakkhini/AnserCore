/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <cstdio>
#include <exception>

#include "dpi_c/context.hpp"
#include "model/models.hpp"
#include "platform/platform.hpp"
#include "service/services.hpp"
#include "session/options.hpp"
#include "session/session.hpp"
#include "session/state.hpp"

int main(int argc, char **argv) {
  ServiceConfig service_config;
  OptionSet options;
  register_platform_options(options);
  service_config.register_options(options);
  register_model_options(options);

  ParseStatus parsed = options.parse(argc, argv);
  if (parsed == ParseStatus::HELP) {
    options.print(argv[0]);
    return 0;
  }
  if (parsed == ParseStatus::ERROR) {
    return 1;
  }

  try {
    SimState state;
    Services services(service_config, state);
    Models models(services.memory);
    // Platform construction and teardown may both invoke DPI.
    DPIContext dpi(services.memory, models, state);
    auto platform = create_platform(argc, argv);
    models.uart.set_output([](uint8_t byte) {
      std::putchar(byte);
      std::fflush(stdout);
    });

    Session simulation(*platform, services, state);
    simulation.run();
    simulation.finish();
    return state.failed();
  } catch (const std::exception &error) {
    std::fprintf(stderr, "%s\n", error.what());
  } catch (...) {
    std::fprintf(stderr, "unknown simulator error\n");
  }
  return 1;
}
