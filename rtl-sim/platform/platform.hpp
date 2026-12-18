/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_PLATFORM_PLATFORM_HPP
#define SIM_PLATFORM_PLATFORM_HPP

#include <memory>

class OptionSet;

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

void register_platform_options(OptionSet &options);
std::unique_ptr<Platform> create_platform(int argc, char **argv);

#endif
