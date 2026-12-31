/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/services.hpp"

#include "service/config.hpp"
#include "service/lightsss/lightsss.hpp"

void ServiceConfig::register_options(OptionSet &options) {
  lightsss.register_options(options);
}

Services::Services(const ServiceConfig &config) {
  if (config.lightsss.enabled)
    lightsss = std::make_unique<LightSSSService>(config.lightsss);
}

Services::~Services() = default;

bool Services::has_finished(uint64_t cycle) const {
  return lightsss && lightsss->replay_complete(cycle);
}

bool Services::checkpoint_due() const {
  return lightsss && lightsss->checkpoint_due();
}

CheckpointRole Services::checkpoint() { return lightsss->checkpoint(); }

void Services::finish(bool failed, uint64_t cycle) {
  if (lightsss)
    lightsss->finish(failed, cycle);
}
