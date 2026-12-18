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

#include "service/service.hpp"

class OptionSet;
struct LightSSSShare;

struct LightSSSConfig {
  bool enabled = false;
  uint32_t slots = 2;
  uint32_t interval = 10;
};

class LightSSSService final : public SimService {
public:
  explicit LightSSSService(const LightSSSConfig &config);
  ~LightSSSService() override;

  const char *name() const override { return "lightsss"; }
  bool on_rising_edge() override;
  void finish(bool error) override;

private:
  bool spawn();
  void wake_up();
  void clear_children();

  uint32_t slots;
  uint64_t interval_milliseconds;
  bool is_child = false;
  bool has_forked = false;
  uint64_t last_fork_milliseconds = 0;
  LightSSSShare *share = nullptr;
  std::deque<int> children;
};

void register_lightsss_options(OptionSet &options);
std::unique_ptr<SimService> create_lightsss();
bool is_lightsss_enabled();

#endif
