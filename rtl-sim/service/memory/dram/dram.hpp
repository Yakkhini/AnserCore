/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_SERVICE_MEMORY_DRAM_HPP
#define SIM_SERVICE_MEMORY_DRAM_HPP

#include <cstdint>
#include <memory>
#ifdef EMU_DRAMSIM3
#include <string>
#endif

class DRAMModel {
public:
  virtual ~DRAMModel() = default;
  virtual bool accept(uint64_t address, bool is_write) = 0;
  virtual bool request(uint64_t address, bool is_write, uint32_t id) = 0;
  virtual void tick() = 0;
  virtual bool complete(bool is_write, uint32_t *id) = 0;
};

#ifdef EMU_DRAMSIM3
std::unique_ptr<DRAMModel> create_dram(const std::string &ini_path,
                                       const std::string &output_dir);
#else
std::unique_ptr<DRAMModel> create_dram();
#endif

#endif
