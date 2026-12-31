/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <ansercore/autoconf.h>

#ifdef CONFIG_DRAM_BACKEND_SIMPLE

#include <cstdint>
#include <deque>
#include <memory>

#include "model/dram/config.hpp"
#include "model/dram/dram.hpp"

struct DRAMModel::Impl {
  std::deque<uint32_t> reads;
  std::deque<uint32_t> writes;

  std::deque<uint32_t> &queue(bool is_write) {
    return is_write ? writes : reads;
  }
};

DRAMModel::DRAMModel(const DRAMConfig &) : impl(std::make_unique<Impl>()) {}

DRAMModel::~DRAMModel() = default;

bool DRAMModel::request(uint64_t, bool is_write, uint32_t id) {
  impl->queue(is_write).push_back(id);
  return true;
}

void DRAMModel::tick() {}

bool DRAMModel::complete(bool is_write, uint32_t *id) {
  auto &pending = impl->queue(is_write);
  if (pending.empty()) {
    return false;
  }
  *id = pending.front();
  pending.pop_front();
  return true;
}

void DRAMConfig::register_options(OptionSet &) {}

#endif
