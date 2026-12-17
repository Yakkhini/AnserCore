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

Services::Services() : memory(create_memory()), lightsss(create_lightsss()) {}

bool Services::on_rising_edge() {
  return memory.on_rising_edge() && (!lightsss || lightsss->on_rising_edge());
}

void Services::finish(bool error) {
  memory.finish(error);
  if (lightsss)
    lightsss->finish(error);
}
