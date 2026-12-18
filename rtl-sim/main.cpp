/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <cstdio>
#include <exception>

#include "model/models.hpp"
#include "service/services.hpp"
#include "session/options.hpp"
#include "session/session.hpp"

int main(int argc, char **argv) {
  OptionSet options;
  register_platform_options(options);
  register_service_options(options);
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
    Session simulation(argc, argv);
    simulation.run();
    simulation.finish();
    return simulation.state() != SessionState::NORMAL;
  } catch (const std::exception &error) {
    std::fprintf(stderr, "%s\n", error.what());
    return 1;
  }
}
