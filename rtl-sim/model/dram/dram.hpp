/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_MODEL_DRAM_DRAM_HPP
#define SIM_MODEL_DRAM_DRAM_HPP

#include <cstdint>
#include <memory>

class OptionSet;

class DRAMModel {
public:
  virtual ~DRAMModel() = default;
  // False means backpressure: no transaction was queued.
  virtual bool request(uint64_t address, bool is_write, uint32_t id) = 0;
  virtual void tick() = 0;
  virtual bool complete(bool is_write, uint32_t *id) = 0;
};

void register_dram_options(OptionSet &options);
std::unique_ptr<DRAMModel> create_dram();

#endif
