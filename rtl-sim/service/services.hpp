/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/lightsss/config.hpp"

#include <cstdint>
#include <memory>
#include <optional>

class LightSSSService;
class OptionSet;

struct ServiceConfig {
  LightSSSConfig lightsss;

  void register_options(OptionSet &options);
};

struct Services {
  explicit Services(const ServiceConfig &config);
  ~Services();
  Services(const Services &) = delete;
  Services &operator=(const Services &) = delete;
  Services(Services &&) = delete;
  Services &operator=(Services &&) = delete;

  // At cycle boundaries, starting at zero before the first post-reset tick.
  [[nodiscard]] bool checkpoint_due() const;
  // Only when a checkpoint is due and the platform is quiescent.
  // Returns the target cycle on replay, or no value in the original run.
  [[nodiscard]] std::optional<uint64_t> checkpoint();
  // Request replay before finish(), which waits for it to complete.
  void replay(uint64_t cycle);
  void finish();

private:
  std::unique_ptr<LightSSSService> lightsss;
};
