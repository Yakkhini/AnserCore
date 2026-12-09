/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/service.hpp"

#include <utility>

#include "service/lightsss/lightsss.hpp"
#include "service/memory/memory.hpp"
#include "session/options.hpp"

namespace {

struct ServiceModule {
  void (*register_options)(OptionSet &);
  std::unique_ptr<SimService> (*create)();
};

const ServiceModule REGISTERED_MODULES[] = {
    {register_memory_options, create_memory},
    {register_lightsss_options, create_lightsss},
};

} // namespace

void register_service_options(OptionSet &options) {
  for (const ServiceModule &module : REGISTERED_MODULES) {
    module.register_options(options);
  }
}

std::vector<std::unique_ptr<SimService>> create_services() {
  std::vector<std::unique_ptr<SimService>> services;
  for (const ServiceModule &module : REGISTERED_MODULES) {
    std::unique_ptr<SimService> service = module.create();
    if (service) {
      services.push_back(std::move(service));
    }
  }
  return services;
}
