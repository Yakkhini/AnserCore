/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/services.hpp"

#include "session/state.hpp"

void ServiceConfig::register_options(OptionSet &options) {
  image.register_options(options);
  lightsss.register_options(options);
}

Services::Services(const ServiceConfig &config, Memory &memory, SimState &state)
    : state(state) {
  load_image(config.image, memory);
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
