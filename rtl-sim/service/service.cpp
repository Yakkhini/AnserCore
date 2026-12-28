/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/services.hpp"

#ifdef CONFIG_DIFFTEST
#include "session/options.hpp"
#include "soc.hpp"

namespace {
bool enable_difftest = false;
uint32_t diff_full_interval = 1;

std::unique_ptr<DiffTest> create_difftest(const Memory &memory) {
  if (!enable_difftest)
    return nullptr;

  static_assert(DUTParams::PMP_ENTRIES == difftest::CsrState::PMP_ENTRIES,
                "DUT and DiffTest must expose the same number of PMP entries");
  difftest::RefConfig config{DUTParams::RESET_PC,
                             {PMAParams::RAM_BASE, memory.ram_bytes()},
                             memory.get_image(),
                             memory.get_image_bytes(),
                             {},
                             DUTParams::MAX_VA_BITS};
  for (auto window : PMAParams::MMIO)
    config.mmio.push_back({window.base, window.size});

  difftest::CompareOptions options;
  options.full_interval = diff_full_interval;
  return std::make_unique<DiffTest>(config, options);
}
} // namespace
#endif

void register_service_options(OptionSet &options) {
  register_memory_options(options);
  register_lightsss_options(options);
  register_watchdog_options(options);
#ifdef CONFIG_DIFFTEST
  options.add("difftest", &enable_difftest,
              "compare architectural events with the reference model");
  options.add("diff-full-interval", &diff_full_interval,
              "with --difftest, also check full state every N retirements "
              "or traps (default 1, 0: incremental only)");
#endif
}

Services::Services()
    : memory(create_memory()), lightsss(create_lightsss()),
#ifdef CONFIG_DIFFTEST
      difftest(create_difftest(memory)),
#endif
      watchdog(create_watchdog()) {
}
