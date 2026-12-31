/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_SERVICE_LIGHTSSS_HPP
#define SIM_SERVICE_LIGHTSSS_HPP

#include "simulation/checkpoint.hpp"

#include <cstdint>
#include <deque>
#include <optional>

struct LightSSSConfig;

class LightSSSService {
public:
  explicit LightSSSService(const LightSSSConfig &config);
  ~LightSSSService();
  LightSSSService(const LightSSSService &) = delete;
  LightSSSService &operator=(const LightSSSService &) = delete;

  [[nodiscard]] bool checkpoint_due() const;
  [[nodiscard]] CheckpointRole checkpoint();
  bool replay_complete(uint64_t cycle) const {
    return failure_cycle && cycle >= *failure_cycle;
  }
  void finish(bool error, uint64_t cycle);

private:
  struct Checkpoint {
    int pid;
    int fd;
  };
  static void retire(Checkpoint child);
  void clear_children();

  uint32_t slots;
  uint64_t interval_milliseconds;
  // The first checkpoint is due before the first post-reset tick.
  uint64_t next_checkpoint = 0;
  std::optional<uint64_t> failure_cycle;
  std::deque<Checkpoint> children;
};

#endif
