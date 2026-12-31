/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/services.hpp"

#include "service/lightsss/lightsss.hpp"

#include <cstdint>
#include <optional>

void ServiceConfig::register_options(OptionSet &options) {
  lightsss.register_options(options);
}

Services::Services(const ServiceConfig &config) {
  if (config.lightsss.enabled)
    lightsss = std::make_unique<LightSSSService>(config.lightsss);
}

Services::~Services() = default;

bool Services::checkpoint_due() const {
  return lightsss && lightsss->checkpoint_due();
}

std::optional<uint64_t> Services::checkpoint() {
  return lightsss->checkpoint();
}

void Services::replay(uint64_t cycle) {
  if (lightsss)
    lightsss->replay(cycle);
}

void Services::finish() { lightsss.reset(); }
