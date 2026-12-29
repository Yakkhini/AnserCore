/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/services.hpp"

#include "simulation/state.hpp"

void ServiceConfig::register_options(OptionSet &options) {
  lightsss.register_options(options);
}

void Services::start(const ServiceConfig &config) {
  if (config.lightsss.enabled)
    lightsss = std::make_unique<LightSSSService>(config.lightsss);
}

void Services::on_cycle(uint64_t cycle) {
  if (lightsss && lightsss->replay_complete(cycle))
    state.request_stop();
}

bool Services::checkpoint_due() const {
  return lightsss && lightsss->checkpoint_due();
}

void Services::finish(uint64_t cycle) {
  if (lightsss)
    lightsss->finish(state.failed(), cycle);
}
