/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <array>
#include <cstdint>
#include <string>
#include <unordered_map>
#include <vector>

namespace mbmb {

constexpr unsigned CACHELINE_BYTES = 64;
constexpr unsigned PAGE_OFFSET_BITS = 12;
constexpr uint64_t PAGE_OFFSET_MASK = (1ULL << PAGE_OFFSET_BITS) - 1;
constexpr uint64_t VADDR_MASK = (1ULL << 48) - 1;
constexpr uint64_t PADDR_MASK = (1ULL << 56) - 1;

enum class LoadSize : uint8_t {
  BYTE = 0,
  HALF = 1,
  WORD = 2,
  DWORD = 3,
};

struct LoadOp {
  std::string name;
  uint8_t pipe = 0;
  uint64_t pc = 0;
  uint64_t src = 0;
  int16_t imm = 0;
  bool signed_ext = false;
  LoadSize size = LoadSize::DWORD;
  uint64_t rob_idx = 0;
  uint64_t prd_idx = 0;
  bool rf_write_enable = true;

  bool expect_tlb_miss = false;
  bool expect_tlb_fault = false;
  bool expect_cache_miss = false;
  bool wait_refill_after = false;
  uint64_t expected_data = 0;
};

struct PageEntry {
  uint64_t ppn = 0;
  bool page_fault = false;
  bool access_fault = false;
};

struct TraceBundle {
  std::unordered_map<uint64_t, std::array<uint8_t, CACHELINE_BYTES>> memory;
  std::unordered_map<uint64_t, PageEntry> page_table;
  std::vector<LoadOp> ops;
};

struct SimConfig {
  bool dump_trace = false;
  std::string trace_path = "out/mbmb/wave.fst";
  uint64_t max_cycles = 5000;
};

TraceBundle generate_load_trace();
int run_simulation(const TraceBundle &trace, const SimConfig &cfg);

} // namespace mbmb
