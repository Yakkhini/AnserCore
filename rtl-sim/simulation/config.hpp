/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/models.hpp"
#include "platform/platform.hpp"
#include "service/services.hpp"
#include "simulation/options.hpp"

#include <string>

struct SimConfig {
  std::string image_path;
  PlatformConfig platform;
  ServiceConfig services;
  ModelConfig models;

  PlatformConfig platform_config() const {
    auto config = platform;
    config.wave_on_replay = services.lightsss.enabled;
    return config;
  }

  void register_options(OptionSet &options) {
    platform.register_options(options);
    options.add("image", &image_path,
                "raw binary loaded at the start of RAM (required)");
    services.register_options(options);
    models.register_options(options);
  }
};
