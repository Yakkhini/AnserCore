/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <autoconf.h>

#ifdef CONFIG_DRAM_BACKEND_SIMPLE

#include <cstdint>
#include <deque>
#include <memory>

#include "model/dram/dram.hpp"

namespace {

class SimpleDRAM final : public DRAMModel {
public:
  bool request(uint64_t, bool is_write, uint32_t id) override {
    queue(is_write).push_back(id);
    return true;
  }

  void tick() override {}

  bool complete(bool is_write, uint32_t *id) override {
    std::deque<uint32_t> &pending = queue(is_write);
    if (pending.empty()) {
      return false;
    }
    *id = pending.front();
    pending.pop_front();
    return true;
  }

private:
  std::deque<uint32_t> &queue(bool is_write) {
    return is_write ? writes : reads;
  }

  std::deque<uint32_t> reads;
  std::deque<uint32_t> writes;
};

} // namespace

void DRAMConfig::register_options(OptionSet &) {}

std::unique_ptr<DRAMModel> create_dram(const DRAMConfig &) {
  return std::make_unique<SimpleDRAM>();
}

#endif
