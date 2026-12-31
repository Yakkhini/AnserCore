/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "simulation/checkpoint.hpp"

#include <cstdint>
#include <memory>

class LightSSSService;
struct ServiceConfig;

struct Services {
  explicit Services(const ServiceConfig &config);
  ~Services();
  Services(const Services &) = delete;
  Services &operator=(const Services &) = delete;
  Services(Services &&) = delete;
  Services &operator=(Services &&) = delete;

  // At cycle boundaries, starting at zero before the first post-reset tick.
  bool has_finished(uint64_t cycle) const;
  [[nodiscard]] bool checkpoint_due() const;
  // Only when a checkpoint is due and the platform is quiescent.
  [[nodiscard]] CheckpointRole checkpoint();
  void finish(bool failed, uint64_t cycle);

private:
  std::unique_ptr<LightSSSService> lightsss;
};
