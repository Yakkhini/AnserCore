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

void register_service_options(OptionSet &options);

struct Services {
  Services();
  Services(const Services &) = delete;
  Services &operator=(const Services &) = delete;
  Services(Services &&) = delete;
  Services &operator=(Services &&) = delete;

  enum class Action { TICK, CHECKPOINT, STOP };

  bool defer_waveform() const { return lightsss != nullptr; }
  [[nodiscard]] Action poll(uint64_t cycle) const;
  // Only after poll requests a checkpoint and the platform is quiescent.
  [[nodiscard]] CheckpointRole checkpoint() { return lightsss->checkpoint(); }
  void finish(bool error, uint64_t cycle);

  MemoryService memory;

private:
  std::unique_ptr<LightSSSService> lightsss;
};
