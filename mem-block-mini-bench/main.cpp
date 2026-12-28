/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "bench.hpp"

#include <iostream>
#include <string>

int main(int argc, char **argv) {
  mbmb::SimConfig cfg;
  for (int i = 1; i < argc; ++i) {
    std::string arg(argv[i]);
    if (arg == "--trace") {
      cfg.dump_trace = true;
      if (i + 1 < argc && argv[i + 1][0] != '-') {
        cfg.trace_path = argv[++i];
      }
    } else if (arg == "-h" || arg == "--help") {
      std::cout << "Usage: VMemBlock [--trace [path.fst]]\n";
      return 0;
    } else {
      std::cerr << "Unknown argument: " << arg << "\n";
      return 2;
    }
  }

  auto trace = mbmb::generate_load_trace();
  return mbmb::run_simulation(trace, cfg);
}
