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
  virtual void tick() = 0;
  virtual bool has_finished() = 0;
  virtual bool has_error() = 0;
  virtual void finish() = 0;
};

void register_platform_options(OptionSet &options);
std::unique_ptr<Platform> create_platform(int argc, char **argv);
void open_waveform();
// Rebuild the simulator thread pool after fork().
void at_clone();

#endif
