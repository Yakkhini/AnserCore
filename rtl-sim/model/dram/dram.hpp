/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_MODEL_DRAM_DRAM_HPP
#define SIM_MODEL_DRAM_DRAM_HPP

#include <autoconf.h>

#include <cstdint>
#include <memory>
#include <string>

class OptionSet;

struct DRAMConfig {
#ifdef CONFIG_DRAM_BACKEND_DRAMSIM3
  std::string ini_path;
  std::string output_dir;
#endif

  void register_options(OptionSet &options);
};

class DRAMModel {
public:
  explicit DRAMModel(const DRAMConfig &config);
  ~DRAMModel();

  // False means backpressure: no transaction was queued.
  bool request(uint64_t address, bool is_write, uint32_t id);
  void tick();
  bool complete(bool is_write, uint32_t *id);

private:
  struct Impl;
  std::unique_ptr<Impl> impl;
};

#endif
