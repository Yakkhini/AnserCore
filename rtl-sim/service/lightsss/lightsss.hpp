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
  explicit LightSSSService(LightSSSConfig settings);
  ~LightSSSService() override;

  const char *name() const override { return "lightsss"; }
  bool on_rising_edge() override;
  void finish(bool error) override;

private:
  void check_config();
  bool spawn();
  void wake_up();
  void clear_children();

  LightSSSConfig config_values;
  bool is_child;
  bool has_forked;
  uint64_t interval_milliseconds;
  uint64_t last_fork_milliseconds;
  LightSSSShare *share;
  std::deque<int> children;
};

void register_lightsss_options(OptionSet &options);
std::unique_ptr<SimService> create_lightsss();
bool is_lightsss_enabled();

#endif
