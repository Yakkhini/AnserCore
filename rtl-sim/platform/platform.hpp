/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_PLATFORM_PLATFORM_HPP
#define SIM_PLATFORM_PLATFORM_HPP

#include <cstdint>
#include <memory>
#include <string>

class OptionSet;

struct PlatformConfig {
  uint32_t reset_cycles = 50;
  bool dump_wave = false;
  bool dump_wave_full = false;
  std::string wave_path;

  void register_options(OptionSet &options);
};

class Platform {
public:
  virtual ~Platform() = default;
  virtual void reset() = 0;
  virtual void tick() = 0;
  virtual bool has_finished() = 0;
  virtual bool has_error() = 0;
  virtual void finish() = 0;
  virtual void open_waveform() = 0;
  // Quiesce worker threads before fork, then restore them in both processes.
  virtual void prepare_clone() = 0;
  virtual void at_clone() = 0;
};

std::unique_ptr<Platform> create_platform(const PlatformConfig &config,
                                          int argc, char **argv);

#endif
