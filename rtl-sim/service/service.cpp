/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/services.hpp"

void register_service_options(OptionSet &options) {
  register_memory_options(options);
  register_lightsss_options(options);
}

Services::Services() : memory(create_memory()), lightsss(create_lightsss()) {}

Services::Action Services::poll(uint64_t cycle) const {
  if (!lightsss)
    return Action::TICK;
  if (lightsss->replay_complete(cycle))
    return Action::STOP;
  return lightsss->checkpoint_due() ? Action::CHECKPOINT : Action::TICK;
}

void Services::finish(bool error, uint64_t cycle) {
  if (lightsss)
    lightsss->finish(error, cycle);
}
