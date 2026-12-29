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

struct LQPtr {
  bool flag = false;
  uint8_t value = 0; // 0..15 (nLQEntries = 16)
};

struct LoadOp {
  std::string name;
  uint8_t pipe = 0;
  uint64_t pc = 0;
  uint64_t src = 0;
  int16_t imm = 0;
  bool signed_ext = false;
  LoadSize size = LoadSize::DWORD;
  LQPtr lq_idx{};
  uint64_t rob_idx = 0;
  uint64_t prd_idx = 0;
  bool rf_write_enable = true;

  bool expect_no_wb = false; // True for faulting loads that must not write back
  uint64_t expected_data = 0;
};

struct TestCase {
  std::string name;
  // One or two ops issued simultaneously (pipe 0 and/or pipe 1).
  std::vector<LoadOp> ops;
  // Expected change in L2 REQ count (-1 means do not check exact delta).
  int expected_l2_reqs = -1;
  // If > 0, deassert loadWB_ready for this many cycles after S0 fire.
  unsigned wb_stall_cycles = 0;
  // If true, verify ops[1] writes back strictly before ops[0] (age
  // arbitration).
  bool expect_second_wb_first = false;
};

struct PageEntry {
  uint64_t ppn = 0;
  bool page_fault = false;
  bool access_fault = false;
  // Number of initial DTLB lookups that return miss before hitting.
  unsigned initial_misses = 0;
};

struct TraceBundle {
  std::unordered_map<uint64_t, std::array<uint8_t, CACHELINE_BYTES>> memory;
  std::unordered_map<uint64_t, PageEntry> page_table;
  std::vector<TestCase> cases;
};

struct SimConfig {
  bool dump_trace = false;
  std::string trace_path = "out/mbmb/wave.fst";
  uint64_t max_cycles = 5000;
};

TraceBundle generate_load_trace();
int run_simulation(const TraceBundle &trace, const SimConfig &cfg);

} // namespace mbmb
