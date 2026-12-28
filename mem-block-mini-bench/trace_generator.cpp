/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "bench.hpp"

#include <cstring>
#include <stdexcept>

namespace mbmb {
namespace {

uint64_t sign_extend_load(uint64_t raw, LoadSize size, bool signed_ext) {
  switch (size) {
  case LoadSize::BYTE: {
    uint8_t v = static_cast<uint8_t>(raw & 0xFFULL);
    return signed_ext ? static_cast<uint64_t>(
                            static_cast<int64_t>(static_cast<int8_t>(v)))
                      : static_cast<uint64_t>(v);
  }
  case LoadSize::HALF: {
    uint16_t v = static_cast<uint16_t>(raw & 0xFFFFULL);
    return signed_ext ? static_cast<uint64_t>(
                            static_cast<int64_t>(static_cast<int16_t>(v)))
                      : static_cast<uint64_t>(v);
  }
  case LoadSize::WORD: {
    uint32_t v = static_cast<uint32_t>(raw & 0xFFFFFFFFULL);
    return signed_ext ? static_cast<uint64_t>(
                            static_cast<int64_t>(static_cast<int32_t>(v)))
                      : static_cast<uint64_t>(v);
  }
  case LoadSize::DWORD:
    return raw;
  }
  throw std::logic_error("invalid load size");
}

unsigned size_bytes(LoadSize size) { return 1U << static_cast<unsigned>(size); }

void write_mem_u64(TraceBundle &trace, uint64_t paddr, uint64_t value) {
  uint64_t line_addr = paddr & ~uint64_t{CACHELINE_BYTES - 1};
  unsigned offset = static_cast<unsigned>(paddr & (CACHELINE_BYTES - 1));
  auto &line = trace.memory[line_addr];
  for (unsigned i = 0; i < 8; ++i) {
    line[offset + i] = static_cast<uint8_t>((value >> (i * 8)) & 0xFFULL);
  }
}

uint64_t read_golden_load(const TraceBundle &trace, uint64_t vaddr,
                          LoadSize size, bool signed_ext) {
  uint64_t vpn = (vaddr & VADDR_MASK) >> PAGE_OFFSET_BITS;
  uint64_t page_off = vaddr & PAGE_OFFSET_MASK;
  const auto &pte = trace.page_table.at(vpn);
  uint64_t paddr = ((pte.ppn << PAGE_OFFSET_BITS) | page_off) & PADDR_MASK;
  uint64_t line_addr = paddr & ~uint64_t{CACHELINE_BYTES - 1};
  unsigned offset = static_cast<unsigned>(paddr & (CACHELINE_BYTES - 1));
  const auto &line = trace.memory.at(line_addr);

  uint64_t raw = 0;
  unsigned nbytes = size_bytes(size);
  for (unsigned i = 0; i < nbytes; ++i) {
    raw |= static_cast<uint64_t>(line[offset + i]) << (i * 8);
  }
  return sign_extend_load(raw, size, signed_ext);
}

LoadOp make_load(const TraceBundle &trace, std::string name, uint8_t pipe,
                 uint64_t pc, uint64_t src, int16_t imm, LoadSize size,
                 bool signed_ext, uint64_t rob_idx, uint64_t prd_idx,
                 bool rf_write_enable = true, bool expect_cache_miss = false,
                 bool wait_refill_after = false) {
  LoadOp op;
  op.name = std::move(name);
  op.pipe = pipe;
  op.pc = pc;
  op.src = src;
  op.imm = imm;
  op.size = size;
  op.signed_ext = signed_ext;
  op.rob_idx = rob_idx;
  op.prd_idx = prd_idx;
  op.rf_write_enable = rf_write_enable;
  op.expect_cache_miss = expect_cache_miss;
  op.wait_refill_after = wait_refill_after;

  uint64_t vaddr = static_cast<uint64_t>(static_cast<int64_t>(src) +
                                         static_cast<int64_t>(imm)) &
                   VADDR_MASK;
  if (!expect_cache_miss) {
    op.expected_data = read_golden_load(trace, vaddr, size, signed_ext);
  }
  return op;
}

} // namespace

TraceBundle generate_load_trace() {
  TraceBundle trace;

  // Map virtual pages to non-identity physical pages, including a VIPT alias
  // where vaddr[13:12] != paddr[13:12].
  constexpr uint64_t VA_PAGE_0 = 0x0000'1234'5000ULL; // vaddr[13:12] = 0b01
  constexpr uint64_t PA_PAGE_0 = 0x0000'8000'2000ULL; // paddr[13:12] = 0b10
  trace.page_table[VA_PAGE_0 >> PAGE_OFFSET_BITS] = {
      PA_PAGE_0 >> PAGE_OFFSET_BITS, false, false};

  // Faulting page (valid TLB hit, pageFault = true)
  constexpr uint64_t VA_FAULT_PAGE = 0x0000'2000'0000ULL;
  trace.page_table[VA_FAULT_PAGE >> PAGE_OFFSET_BITS] = {
      0x0000'8001'0000ULL >> PAGE_OFFSET_BITS, true, false};

  // Five distinct physical pages mapping to the same DCache set (set 0) to
  // exercise 4-way PLRU eviction via Compact-CHI Evict.
  constexpr uint64_t VA_EVICT_BASE = 0x0000'4000'0000ULL;
  constexpr uint64_t PA_EVICT_BASE = 0x0000'9000'0000ULL;
  for (uint64_t w = 0; w < 5; ++w) {
    uint64_t va_page = VA_EVICT_BASE + (w << 14); // Same vaddr[13:6] (set 0)
    uint64_t pa_page = PA_EVICT_BASE + (w << 14);
    trace.page_table[va_page >> PAGE_OFFSET_BITS] = {
        pa_page >> PAGE_OFFSET_BITS, false, false};
    write_mem_u64(trace, pa_page + 0x00, 0xCAFE'0000'0000'0000ULL | w);
  }

  // Populate cacheline 0 at PA_PAGE_0 + 0x000 (both 256-bit beats: 0..31 and
  // 32..63) with distinctive signed/unsigned byte patterns.
  write_mem_u64(trace, PA_PAGE_0 + 0x00, 0xFE7A'8001'8000'1234ULL);
  write_mem_u64(trace, PA_PAGE_0 + 0x08, 0x1122'3344'5566'7788ULL);
  write_mem_u64(trace, PA_PAGE_0 + 0x10, 0xFEDC'BA98'7654'3210ULL);
  write_mem_u64(trace, PA_PAGE_0 + 0x18, 0x0123'4567'89AB'CDEFULL);
  write_mem_u64(trace, PA_PAGE_0 + 0x20, 0xDEAD'BEEF'8000'0001ULL); // beat 1
  write_mem_u64(trace, PA_PAGE_0 + 0x28, 0xA5A5'5A5A'1234'5678ULL);
  write_mem_u64(trace, PA_PAGE_0 + 0x30, 0x7FFF'8000'FF01'007FULL);
  write_mem_u64(trace, PA_PAGE_0 + 0x38, 0x9988'7766'5544'3322ULL);

  uint64_t rob = 1;
  uint64_t pc = 0x8000'0000ULL;

  // 1. Cold miss on pipe 0 -> triggers Compact-CHI ReadShared & refill
  trace.ops.push_back(make_load(trace, "cold_miss_pipe0", 0, pc, VA_PAGE_0, 0,
                                LoadSize::DWORD, false, rob++, 10, true,
                                /*expect_cache_miss=*/true,
                                /*wait_refill_after=*/true));
  pc += 4;

  // 2. Hit on pipe 0: LD from beat 0 and beat 1 (positive imm)
  trace.ops.push_back(make_load(trace, "hit_ld_beat0_pipe0", 0, pc, VA_PAGE_0,
                                0, LoadSize::DWORD, false, rob++, 11));
  pc += 4;
  trace.ops.push_back(make_load(trace, "hit_ld_beat1_pipe0", 0, pc, VA_PAGE_0,
                                0x20, LoadSize::DWORD, false, rob++, 12));
  pc += 4;

  // 3. Negative 12-bit signed imm test: (VA_PAGE_0 + 0x40) + (-8) = +0x38
  trace.ops.push_back(make_load(trace, "hit_ld_neg_imm_pipe1", 1, pc,
                                VA_PAGE_0 + 0x40, -8, LoadSize::DWORD, false,
                                rob++, 13));
  pc += 4;

  // 4. All byte/half/word signed & unsigned load variants at varied offsets
  trace.ops.push_back(make_load(trace, "hit_lb_neg_off7", 0, pc, VA_PAGE_0, 7,
                                LoadSize::BYTE, true, rob++, 14));
  pc += 4;
  trace.ops.push_back(make_load(trace, "hit_lbu_neg_off7", 1, pc, VA_PAGE_0, 7,
                                LoadSize::BYTE, false, rob++, 15));
  pc += 4;
  trace.ops.push_back(make_load(trace, "hit_lb_pos_off6", 0, pc, VA_PAGE_0, 6,
                                LoadSize::BYTE, true, rob++, 16));
  pc += 4;
  trace.ops.push_back(make_load(trace, "hit_lh_neg_off4", 1, pc, VA_PAGE_0, 4,
                                LoadSize::HALF, true, rob++, 17));
  pc += 4;
  trace.ops.push_back(make_load(trace, "hit_lhu_neg_off4", 0, pc, VA_PAGE_0, 4,
                                LoadSize::HALF, false, rob++, 18));
  pc += 4;
  trace.ops.push_back(make_load(trace, "hit_lh_pos_off0", 1, pc, VA_PAGE_0, 0,
                                LoadSize::HALF, true, rob++, 19));
  pc += 4;
  trace.ops.push_back(make_load(trace, "hit_lw_neg_off0", 0, pc, VA_PAGE_0, 0,
                                LoadSize::WORD, true, rob++, 20));
  pc += 4;
  trace.ops.push_back(make_load(trace, "hit_lwu_neg_off0", 1, pc, VA_PAGE_0, 0,
                                LoadSize::WORD, false, rob++, 21));
  pc += 4;
  trace.ops.push_back(make_load(trace, "hit_lw_pos_off28", 0, pc, VA_PAGE_0,
                                0x28, LoadSize::WORD, true, rob++, 22));
  pc += 4;
  trace.ops.push_back(make_load(trace, "hit_lw_neg_off2c", 1, pc, VA_PAGE_0,
                                0x2C, LoadSize::WORD, true, rob++, 23));
  pc += 4;

  // 5. rfWriteEnable = false pass-through check (e.g. ld x0, ...)
  trace.ops.push_back(make_load(trace, "hit_ld_rfwen_false", 0, pc, VA_PAGE_0,
                                0x10, LoadSize::DWORD, false, rob++, 0,
                                /*rf_write_enable=*/false));
  pc += 4;

  // 6. DTLB miss test: must kill DCache in S1 (no L2 req, no writeback)
  {
    LoadOp miss_op;
    miss_op.name = "dtlb_miss_kill_pipe0";
    miss_op.pipe = 0;
    miss_op.pc = pc;
    miss_op.src = 0x0000'3333'0000ULL; // Unmapped VPN
    miss_op.imm = 0;
    miss_op.size = LoadSize::DWORD;
    miss_op.rob_idx = rob++;
    miss_op.prd_idx = 24;
    miss_op.rf_write_enable = true;
    miss_op.expect_tlb_miss = true;
    trace.ops.push_back(miss_op);
    pc += 4;
  }

  // 7. DTLB page fault test: must kill DCache in S1 (no L2 req, no writeback)
  {
    LoadOp fault_op;
    fault_op.name = "dtlb_fault_kill_pipe1";
    fault_op.pipe = 1;
    fault_op.pc = pc;
    fault_op.src = VA_FAULT_PAGE;
    fault_op.imm = 0;
    fault_op.size = LoadSize::WORD;
    fault_op.rob_idx = rob++;
    fault_op.prd_idx = 25;
    fault_op.rf_write_enable = true;
    fault_op.expect_tlb_fault = true;
    trace.ops.push_back(fault_op);
    pc += 4;
  }

  // 8. 4-way set fill + 5th-way eviction test on set 0
  for (uint64_t w = 0; w < 5; ++w) {
    uint64_t va = VA_EVICT_BASE + (w << 14);
    uint8_t pipe = static_cast<uint8_t>(w & 1);
    trace.ops.push_back(make_load(trace, "evict_miss_w" + std::to_string(w),
                                  pipe, pc, va, 0, LoadSize::DWORD, false,
                                  rob++, 30 + w, true,
                                  /*expect_cache_miss=*/true,
                                  /*wait_refill_after=*/true));
    pc += 4;
    trace.ops.push_back(make_load(trace, "evict_hit_w" + std::to_string(w),
                                  pipe, pc, va, 0, LoadSize::DWORD, false,
                                  rob++, 40 + w));
    pc += 4;
  }

  return trace;
}

} // namespace mbmb
