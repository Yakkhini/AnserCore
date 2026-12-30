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
  bool wave_on_replay = false;
  bool dump_wave_full = false;
  std::string wave_path;

  void register_options(OptionSet &options);
};

class Platform {
public:
  Platform(const PlatformConfig &config, int argc, char **argv);
  ~Platform();

  // Start waveform recording if requested, then reset the DUT.
  void start();
  void tick();
  bool has_finished() const;
  bool has_error() const;
  void finish();
  void open_waveform();
  // Quiesce worker threads before fork, then restore them in both processes.
  void prepare_clone();
  void at_clone();

private:
  struct Impl;
  PlatformConfig config;
  std::unique_ptr<Impl> impl;
};

#endif
