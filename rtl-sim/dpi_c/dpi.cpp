/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "dpi_c/dpi.hpp"

#include <utility>

#include "dpi_c/soft_mmu/mmu.hpp"

namespace {

struct DPIEntry {
  void (*register_options)(OptionSet &);
  std::unique_ptr<DPIModule> (*create)();
};

const DPIEntry REGISTERED_MODULES[] = {
    {register_mmu_options, create_mmu},
};

} // namespace

void register_dpi_options(OptionSet &options) {
  for (const DPIEntry &module : REGISTERED_MODULES) {
    module.register_options(options);
  }
}

std::vector<std::unique_ptr<DPIModule>> create_dpi_modules() {
  std::vector<std::unique_ptr<DPIModule>> modules;
  for (const DPIEntry &module : REGISTERED_MODULES) {
    std::unique_ptr<DPIModule> created = module.create();
    if (created) {
      modules.push_back(std::move(created));
    }
  }
  return modules;
}
