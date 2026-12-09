/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_SERVICE_SERVICE_HPP
#define SIM_SERVICE_SERVICE_HPP

#include <memory>
#include <vector>

class OptionSet;

class SimService {
public:
  virtual ~SimService() = default;
  virtual const char *name() const = 0;
  virtual bool on_rising_edge() = 0;
  virtual void finish(bool) {}
};

void register_service_options(OptionSet &options);
std::vector<std::unique_ptr<SimService>> create_services();

#endif
