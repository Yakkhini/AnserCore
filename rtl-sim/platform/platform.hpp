/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_PLATFORM_PLATFORM_HPP
#define SIM_PLATFORM_PLATFORM_HPP

#include "platform/config.hpp"
#include "simulation/checkpoint.hpp"

#include <functional>
#include <memory>

class Platform {
public:
  Platform(const PlatformConfig &config, int argc, char **argv);
  ~Platform();

  // Reset once after the image and DPI callbacks are ready.
  void reset();
  void tick();
  bool has_finished() const;
  bool has_error() const;
  void finish();
  void open_waveform();

  // Keep workers stopped until the parent continues or the child replays.
  [[nodiscard]] CheckpointRole
  checkpoint(const std::function<CheckpointRole()> &save);

private:
  struct Impl;
  PlatformConfig config;
  std::unique_ptr<Impl> impl;
};

#endif
