/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <cstdio>
#include <exception>

#include "simulation/config.hpp"
#include "simulation/options.hpp"
#include "simulation/simulation.hpp"

int main(int argc, char **argv) {
  SimConfig config;
  OptionSet options;
  config.register_options(options);

  ParseStatus parsed = options.parse(argc, argv);
  if (parsed == ParseStatus::HELP) {
    options.print(argv[0]);
    return 0;
  }
  if (parsed == ParseStatus::ERROR) {
    return 1;
  }

  try {
    Simulation simulation(config, argc, argv);
    return simulation.run();
  } catch (const std::exception &error) {
    std::fprintf(stderr, "%s\n", error.what());
  } catch (...) {
    std::fprintf(stderr, "unknown simulator error\n");
  }
  return 1;
}
