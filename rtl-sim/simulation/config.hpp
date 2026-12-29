/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/models.hpp"
#include "platform/platform.hpp"
#include "service/services.hpp"

class OptionSet;

struct SimConfig {
  PlatformConfig platform;
  ServiceConfig services;
  ModelConfig models;

  void register_options(OptionSet &options) {
    platform.register_options(options);
    services.register_options(options);
    models.register_options(options);
  }
};
