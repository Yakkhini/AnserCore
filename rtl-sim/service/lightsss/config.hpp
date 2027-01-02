/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstdint>

class OptionSet;

struct LightSSSConfig {
  bool enabled = false;
  uint32_t slots = 2;
  uint32_t interval = 10;

  void register_options(OptionSet &options);
};
