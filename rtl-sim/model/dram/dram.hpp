/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_MODEL_DRAM_DRAM_HPP
#define SIM_MODEL_DRAM_DRAM_HPP

#include <cstdint>
#include <memory>

struct DRAMConfig;

class DRAMModel {
public:
  static constexpr unsigned LINE_BYTES = 64;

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
