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

struct ServiceConfig {
  MemoryConfig memory;
  LightSSSConfig lightsss;

  void register_options(OptionSet &options);
};

struct Services {
  explicit Services(const ServiceConfig &config);
  Services(const Services &) = delete;
  Services &operator=(const Services &) = delete;
  Services(Services &&) = delete;
  Services &operator=(Services &&) = delete;

  enum class Action { TICK, CHECKPOINT, STOP };

  bool defer_waveform() const { return lightsss != nullptr; }
  // At cycle boundaries, starting at zero before the first post-reset tick.
  [[nodiscard]] Action on_cycle(uint64_t cycle) const;
  // Only after on_cycle requests a checkpoint and the platform is quiescent.
  [[nodiscard]] CheckpointRole checkpoint() { return lightsss->checkpoint(); }
  void finish(bool error, uint64_t cycle);

  MemoryService memory;

private:
  std::unique_ptr<LightSSSService> lightsss;
};
