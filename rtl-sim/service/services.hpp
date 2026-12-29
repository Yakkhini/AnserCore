/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/lightsss/lightsss.hpp"
#include "service/memory/memory.hpp"

#include <cstdint>
#include <memory>

class OptionSet;
class SimState;

struct ServiceConfig {
  MemoryConfig memory;
  LightSSSConfig lightsss;

  void register_options(OptionSet &options);
};

struct Services {
  Services(const ServiceConfig &config, SimState &state);
  Services(const Services &) = delete;
  Services &operator=(const Services &) = delete;
  Services(Services &&) = delete;
  Services &operator=(Services &&) = delete;

  bool defer_waveform() const { return lightsss != nullptr; }
  // At cycle boundaries, starting at zero before the first post-reset tick.
  void on_cycle(uint64_t cycle);
  [[nodiscard]] bool checkpoint_due() const;
  // Only when a checkpoint is due and the platform is quiescent.
  [[nodiscard]] CheckpointRole checkpoint() { return lightsss->checkpoint(); }
  void finish(uint64_t cycle);

  MemoryService memory;

private:
  SimState &state;
  std::unique_ptr<LightSSSService> lightsss;
};
