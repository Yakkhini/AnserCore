/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/services.hpp"

void ServiceConfig::register_options(OptionSet &options) {
  memory.register_options(options);
  lightsss.register_options(options);
}

Services::Services(const ServiceConfig &config) : memory(config.memory) {
  if (config.lightsss.enabled)
    lightsss = std::make_unique<LightSSSService>(config.lightsss);
}

Services::Action Services::on_cycle(uint64_t cycle) const {
  if (lightsss) {
    if (lightsss->replay_complete(cycle))
      return Action::STOP;
    if (lightsss->checkpoint_due())
      return Action::CHECKPOINT;
  }
  return Action::TICK;
}

void Services::finish(bool error, uint64_t cycle) {
  if (lightsss)
    lightsss->finish(error, cycle);
}
