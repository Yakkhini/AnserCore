/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_DPI_DPI_HPP
#define SIM_DPI_DPI_HPP

#include <memory>
#include <vector>

class OptionSet;

// RTL calls these during eval(). Session only constructs them before the
// platform and keeps them alive until the simulation ends.
class DPIModule {
public:
  virtual ~DPIModule() = default;
};

void register_dpi_options(OptionSet &options);
std::vector<std::unique_ptr<DPIModule>> create_dpi_modules();

#endif
