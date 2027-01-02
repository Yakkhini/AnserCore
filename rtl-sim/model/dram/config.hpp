/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <ansercore/autoconf.h>

#include <string>

class OptionSet;

struct DRAMConfig {
#ifdef CONFIG_DRAM_BACKEND_DRAMSIM3
  std::string ini_path;
  std::string output_dir;
#endif

  void register_options(OptionSet &options);
};
