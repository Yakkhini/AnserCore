/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/services.hpp"

#include "service/lightsss/lightsss.hpp"

void register_service_options(OptionSet &options) {
  register_memory_options(options);
  register_lightsss_options(options);
}

Services::Services() : memory(create_memory()), lightsss(create_lightsss()) {
  active.push_back(&memory);
  if (lightsss)
    active.push_back(lightsss.get());
}

bool Services::on_rising_edge() {
  for (auto *service : active) {
    if (!service->on_rising_edge())
      return false;
  }
  return true;
}

void Services::finish(bool error) {
  for (auto *service : active)
    service->finish(error);
}
