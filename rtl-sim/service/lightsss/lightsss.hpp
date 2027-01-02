/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_SERVICE_LIGHTSSS_HPP
#define SIM_SERVICE_LIGHTSSS_HPP

#include <cstdint>
#include <optional>
#include <vector>

struct LightSSSConfig;

class LightSSSService {
public:
  explicit LightSSSService(const LightSSSConfig &config);
  ~LightSSSService();
  LightSSSService(const LightSSSService &) = delete;
  LightSSSService &operator=(const LightSSSService &) = delete;

  [[nodiscard]] bool checkpoint_due() const;
  // The parent returns immediately; only a child selected for replay
  // returns a target cycle.
  [[nodiscard]] std::optional<uint64_t> checkpoint();
  void replay(uint64_t cycle);

private:
  struct Checkpoint {
    int pid;
    int fd;
  };
  static void retire(Checkpoint child);

  uint32_t slots;
  uint64_t interval_milliseconds;
  // The first checkpoint is due before the first post-reset tick.
  uint64_t next_checkpoint = 0;
  std::vector<Checkpoint> children;
};

#endif
