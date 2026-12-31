/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstdint>
#include <string>

class OptionSet;

struct PlatformConfig {
  uint32_t reset_cycles = 50;
  bool dump_wave = false;
  bool wave_on_replay = false;
  bool dump_wave_full = false;
  std::string wave_path;

  void register_options(OptionSet &options);
};
