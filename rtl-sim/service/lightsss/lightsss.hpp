/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_SERVICE_LIGHTSSS_HPP
#define SIM_SERVICE_LIGHTSSS_HPP

#include <cstdint>
#include <deque>
#include <memory>
#include <optional>

class OptionSet;

enum class CheckpointRole { PARENT, REPLAY, ERROR };

struct LightSSSConfig {
  bool enabled = false;
  uint32_t slots = 2;
  uint32_t interval = 10;
};

class LightSSSService {
public:
  explicit LightSSSService(const LightSSSConfig &config);
  ~LightSSSService();
  LightSSSService(const LightSSSService &) = delete;
  LightSSSService &operator=(const LightSSSService &) = delete;

  [[nodiscard]] bool checkpoint_due() const;
  CheckpointRole checkpoint();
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

void register_lightsss_options(OptionSet &options);
std::unique_ptr<LightSSSService> create_lightsss();

#endif
