/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/lightsss/config.hpp"

class OptionSet;

struct ServiceConfig {
  LightSSSConfig lightsss;

  void register_options(OptionSet &options);
};
