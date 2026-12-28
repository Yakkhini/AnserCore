/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/services.hpp"

void register_service_options(OptionSet &options) {
  register_memory_options(options);
  register_lightsss_options(options);
  register_watchdog_options(options);
}

Services::Services()
    : memory(create_memory()), lightsss(create_lightsss()),
      watchdog(create_watchdog()) {}
