/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_PLATFORM_PLATFORM_HPP
#define SIM_PLATFORM_PLATFORM_HPP

#include <cstdint>
#include <functional>
#include <memory>
#include <string>

class OptionSet;

struct PlatformConfig {
  uint32_t reset_cycles = 50;
  bool dump_wave = false;
  bool wave_on_replay = false;
  bool dump_wave_full = false;
  std::string wave_path;

  void register_options(OptionSet &options);
};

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

  // Run save synchronously while the worker threads are stopped.
  // If checkpointing throws, the platform may only be destroyed.
  void checkpoint(const std::function<void()> &save);

private:
  struct Impl;
  PlatformConfig config;
  std::unique_ptr<Impl> impl;
};

#endif
