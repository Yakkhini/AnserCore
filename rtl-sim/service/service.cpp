/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/services.hpp"

#ifdef CONFIG_DIFFTEST_RVISS
#include "session/options.hpp"
#include "soc.hpp"

namespace {
bool enable_difftest = false;
} // namespace
#endif

void register_service_options(OptionSet &options) {
  register_memory_options(options);
  register_lightsss_options(options);
  register_watchdog_options(options);
#ifdef CONFIG_DIFFTEST_RVISS
  options.add("difftest", &enable_difftest,
              "compare committed state with RVISS");
#endif
}

Services::Services()
    : memory(create_memory()), lightsss(create_lightsss()),
      watchdog(create_watchdog()) {
#ifdef CONFIG_DIFFTEST_RVISS
  if (enable_difftest) {
    difftest::RefConfig config{{PMAParams::RAM_BASE, memory.ram_bytes()},
                               memory.get_image(),
                               memory.get_image_bytes(),
                               {}};
    for (auto window : PMAParams::MMIO)
      config.mmio.push_back({window.base, window.size});
    difftest = std::make_unique<DiffTest>(config);
  }
#endif
}
