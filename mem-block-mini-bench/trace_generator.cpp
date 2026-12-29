/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "bench.hpp"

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

class SeqAlloc {
public:
  LQPtr next_lq() {
    LQPtr ptr{flag_, val_};
    if (++val_ == 16) {
      val_ = 0;
      flag_ = !flag_;
    }
    return ptr;
  }
  uint64_t next_rob() { return rob_++; }
  uint64_t next_pc() {
    uint64_t cur = pc_;
    pc_ += 4;
    return cur;
  }

private:
  bool flag_ = false;
  uint8_t val_ = 0;
  uint64_t rob_ = 1;
  uint64_t pc_ = 0x8000'0000ULL;
};

LoadOp make_load(const TraceBundle &trace, SeqAlloc &alloc, std::string name,
                 uint8_t pipe, uint64_t src, int16_t imm, LoadSize size,
                 bool signed_ext, uint64_t prd_idx,
                 bool rf_write_enable = true) {
  LoadOp op;
  op.name = std::move(name);
  op.pipe = pipe;
  op.pc = alloc.next_pc();
  op.src = src;
  op.imm = imm;
  op.size = size;
  op.signed_ext = signed_ext;
  op.lq_idx = alloc.next_lq();
  op.rob_idx = alloc.next_rob();
  op.prd_idx = prd_idx;
  op.rf_write_enable = rf_write_enable;

  uint64_t vaddr = static_cast<uint64_t>(static_cast<int64_t>(src) +
                                         static_cast<int64_t>(imm)) &
                   VADDR_MASK;
  op.expected_data = read_golden_load(trace, vaddr, size, signed_ext);
  return op;
}

void push_single(TraceBundle &trace, LoadOp op, int expected_l2_reqs = -1,
                 unsigned wb_stall_cycles = 0) {
  TestCase tc;
  tc.name = op.name;
  tc.expected_l2_reqs = expected_l2_reqs;
  tc.wb_stall_cycles = wb_stall_cycles;
  tc.ops.push_back(std::move(op));
  trace.cases.push_back(std::move(tc));
}

} // namespace

TraceBundle generate_load_trace() {
  TraceBundle trace;
  SeqAlloc alloc;

  // Page 0: VIPT alias where vaddr[13:12] = 0b01 != paddr[13:12] = 0b10
  constexpr uint64_t VA_PAGE_0 = 0x0000'1234'5000ULL;
  constexpr uint64_t PA_PAGE_0 = 0x0000'8000'2000ULL;
  trace.page_table[VA_PAGE_0 >> PAGE_OFFSET_BITS] = {
      PA_PAGE_0 >> PAGE_OFFSET_BITS, false, false, 0};

  // Page for dual-pipe MSHR merge test
  constexpr uint64_t VA_MERGE_PAGE = 0x0000'1235'0000ULL;
  constexpr uint64_t PA_MERGE_PAGE = 0x0000'8002'0000ULL;
  trace.page_table[VA_MERGE_PAGE >> PAGE_OFFSET_BITS] = {
      PA_MERGE_PAGE >> PAGE_OFFSET_BITS, false, false, 0};

  // Page with initial DTLB miss = 1 -> exercises TLB miss replay + DCache miss
  // replay back-to-back on the same lqIdx slot.
  constexpr uint64_t VA_TLB_MISS_PAGE = 0x0000'1236'0000ULL;
  constexpr uint64_t PA_TLB_MISS_PAGE = 0x0000'8003'0000ULL;
  trace.page_table[VA_TLB_MISS_PAGE >> PAGE_OFFSET_BITS] = {
      PA_TLB_MISS_PAGE >> PAGE_OFFSET_BITS, false, false, 1};

  // Faulting page (valid TLB hit, pageFault = true)
  constexpr uint64_t VA_FAULT_PAGE = 0x0000'2000'0000ULL;
  trace.page_table[VA_FAULT_PAGE >> PAGE_OFFSET_BITS] = {
      0x0000'8001'0000ULL >> PAGE_OFFSET_BITS, true, false, 0};

  // Five distinct pages mapping to the same DCache set (set 0) for 4-way PLRU
  // eviction testing via Compact-CHI Evict.
  constexpr uint64_t VA_EVICT_BASE = 0x0000'4000'0000ULL;
  constexpr uint64_t PA_EVICT_BASE = 0x0000'9000'0000ULL;
  for (uint64_t w = 0; w < 5; ++w) {
    uint64_t va_page = VA_EVICT_BASE + (w << 14);
    uint64_t pa_page = PA_EVICT_BASE + (w << 14);
    trace.page_table[va_page >> PAGE_OFFSET_BITS] = {
        pa_page >> PAGE_OFFSET_BITS, false, false, 0};
    write_mem_u64(trace, pa_page + 0x00, 0xCAFE'0000'0000'0000ULL | w);
  }

  // Populate PA_PAGE_0 cacheline 0 (set 0x40, both 256-bit beats)
  write_mem_u64(trace, PA_PAGE_0 + 0x00, 0xFE7A'8001'8000'1234ULL);
  write_mem_u64(trace, PA_PAGE_0 + 0x08, 0x1122'3344'5566'7788ULL);
  write_mem_u64(trace, PA_PAGE_0 + 0x10, 0xFEDC'BA98'7654'3210ULL);
  write_mem_u64(trace, PA_PAGE_0 + 0x18, 0x0123'4567'89AB'CDEFULL);
  write_mem_u64(trace, PA_PAGE_0 + 0x20, 0xDEAD'BEEF'8000'0001ULL);
  write_mem_u64(trace, PA_PAGE_0 + 0x28, 0xA5A5'5A5A'1234'5678ULL);
  write_mem_u64(trace, PA_PAGE_0 + 0x30, 0x7FFF'8000'FF01'007FULL);
  write_mem_u64(trace, PA_PAGE_0 + 0x38, 0x9988'7766'5544'3322ULL);

  // Populate PA_PAGE_0 cacheline 1 (different set: +0x40, same bank 0!) for
  // bank conflict testing against cacheline 0.
  write_mem_u64(trace, PA_PAGE_0 + 0x40, 0xBADC'0FFE'E123'4567ULL);

  // Populate MSHR merge test line (both beats)
  write_mem_u64(trace, PA_MERGE_PAGE + 0x00, 0x1234'5678'9ABC'DEF0ULL);
  write_mem_u64(trace, PA_MERGE_PAGE + 0x28, 0x0FED'CBA9'8765'4321ULL);

  // Populate TLB miss test line
  write_mem_u64(trace, PA_TLB_MISS_PAGE + 0x08, 0x55AA'CC33'7788'9911ULL);

  // 1. Single-issue cold miss -> automatic L2 refill -> replay -> writeback!
  push_single(trace,
              make_load(trace, alloc, "cold_miss_auto_replay_pipe0", 0,
                        VA_PAGE_0, 0, LoadSize::DWORD, false, 10),
              /*expected_l2_reqs=*/1);

  // 2. Subsequent hits: beat 1, negative imm, all 8 scalar load formats,
  //    rfWriteEnable=false.
  push_single(trace,
              make_load(trace, alloc, "hit_ld_beat1_pipe0", 0, VA_PAGE_0, 0x20,
                        LoadSize::DWORD, false, 11),
              /*expected_l2_reqs=*/0);
  push_single(trace,
              make_load(trace, alloc, "hit_ld_neg_imm_pipe1", 1,
                        VA_PAGE_0 + 0x40, -8, LoadSize::DWORD, false, 12),
              /*expected_l2_reqs=*/0);
  push_single(trace,
              make_load(trace, alloc, "hit_lb_neg_off7", 0, VA_PAGE_0, 7,
                        LoadSize::BYTE, true, 13),
              0);
  push_single(trace,
              make_load(trace, alloc, "hit_lbu_neg_off7", 1, VA_PAGE_0, 7,
                        LoadSize::BYTE, false, 14),
              0);
  push_single(trace,
              make_load(trace, alloc, "hit_lb_pos_off6", 0, VA_PAGE_0, 6,
                        LoadSize::BYTE, true, 15),
              0);
  push_single(trace,
              make_load(trace, alloc, "hit_lh_neg_off4", 1, VA_PAGE_0, 4,
                        LoadSize::HALF, true, 16),
              0);
  push_single(trace,
              make_load(trace, alloc, "hit_lhu_neg_off4", 0, VA_PAGE_0, 4,
                        LoadSize::HALF, false, 17),
              0);
  push_single(trace,
              make_load(trace, alloc, "hit_lh_pos_off0", 1, VA_PAGE_0, 0,
                        LoadSize::HALF, true, 18),
              0);
  push_single(trace,
              make_load(trace, alloc, "hit_lw_neg_off0", 0, VA_PAGE_0, 0,
                        LoadSize::WORD, true, 19),
              0);
  push_single(trace,
              make_load(trace, alloc, "hit_lwu_neg_off0", 1, VA_PAGE_0, 0,
                        LoadSize::WORD, false, 20),
              0);
  push_single(trace,
              make_load(trace, alloc, "hit_lw_pos_off28", 0, VA_PAGE_0, 0x28,
                        LoadSize::WORD, true, 21),
              0);
  push_single(trace,
              make_load(trace, alloc, "hit_lw_neg_off2c", 1, VA_PAGE_0, 0x2C,
                        LoadSize::WORD, true, 22),
              0);
  push_single(trace,
              make_load(trace, alloc, "hit_ld_rfwen_false", 0, VA_PAGE_0, 0x10,
                        LoadSize::DWORD, false, 0, /*rf_write_enable=*/false),
              0);

  // 3. Dual-pipe same-cycle MSHR merge: both pipes miss to same 64B line,
  //    expecting exactly 1 L2 ReadShared and both loads waking up and writing
  //    back.
  {
    TestCase tc;
    tc.name = "mshr_merge_dual_pipe_miss";
    tc.expected_l2_reqs = 1;
    tc.ops.push_back(make_load(trace, alloc, "merge_p0", 0, VA_MERGE_PAGE, 0x00,
                               LoadSize::DWORD, false, 23));
    tc.ops.push_back(make_load(trace, alloc, "merge_p1", 1, VA_MERGE_PAGE, 0x28,
                               LoadSize::DWORD, false, 24));
    trace.cases.push_back(std::move(tc));
  }

  // 4. Dual-pipe same-cycle Bank Conflict (different sets, same bank 0):
  //    First warm cacheline 1 (+0x40), then issue older load on pipe 1 and
  //    younger load on pipe 0 in the exact same cycle. Older load (pipe 1)
  //    must win bank arbitration and write back strictly before younger load
  //    (pipe 0), which automatically replays from LoadQueue.
  push_single(trace,
              make_load(trace, alloc, "warm_line1_for_bank_conflict", 1,
                        VA_PAGE_0, 0x40, LoadSize::DWORD, false, 25),
              /*expected_l2_reqs=*/1);
  {
    // Allocate older lqIdx first for pipe 1, younger lqIdx second for pipe 0.
    LoadOp older_p1 = make_load(trace, alloc, "conflict_older_p1", 1, VA_PAGE_0,
                                0x40, LoadSize::DWORD, false, 26);
    LoadOp younger_p0 = make_load(trace, alloc, "conflict_younger_p0", 0,
                                  VA_PAGE_0, 0x00, LoadSize::DWORD, false, 27);
    TestCase tc;
    tc.name = "bank_conflict_age_arb_and_replay";
    tc.expected_l2_reqs = 0;
    tc.expect_second_wb_first = true; // ops[1] is older_p1
    tc.ops.push_back(std::move(younger_p0));
    tc.ops.push_back(std::move(older_p1));
    trace.cases.push_back(std::move(tc));
  }

  // 5. DTLB miss -> S1 kill -> LoadQueue replay -> DTLB hit -> DCache
  //    cold miss -> L2 refill -> LoadQueue replay -> DCache hit!
  push_single(trace,
              make_load(trace, alloc, "dtlb_miss_then_dcache_miss_auto_replay",
                        0, VA_TLB_MISS_PAGE, 0x08, LoadSize::DWORD, false, 28),
              /*expected_l2_reqs=*/1);

  // 6. DTLB page fault -> must kill DCache in S1 and NOT replay or write back.
  {
    LoadOp fault_op;
    fault_op.name = "dtlb_fault_no_replay";
    fault_op.pipe = 1;
    fault_op.pc = alloc.next_pc();
    fault_op.src = VA_FAULT_PAGE;
    fault_op.imm = 0;
    fault_op.size = LoadSize::WORD;
    fault_op.lq_idx = alloc.next_lq();
    fault_op.rob_idx = alloc.next_rob();
    fault_op.prd_idx = 29;
    fault_op.rf_write_enable = true;
    fault_op.expect_no_wb = true;
    push_single(trace, std::move(fault_op), /*expected_l2_reqs=*/0);
  }

  // 7. Write-back backpressure -> S2 must not stall DCache; instead enqueues
  //    into LoadQueue for replay and completes once wb.ready returns high.
  push_single(trace,
              make_load(trace, alloc, "wb_backpressure_auto_replay", 0,
                        VA_PAGE_0, 0x18, LoadSize::DWORD, false, 30),
              /*expected_l2_reqs=*/0, /*wb_stall_cycles=*/4);

  // 8. 4-way set eviction: issue 5 distinct lines in set 0 ONCE each -> every
  //    one automatically misses, refills (5th triggers Evict), replays, and
  //    writes back.
  for (uint64_t w = 0; w < 5; ++w) {
    uint64_t va = VA_EVICT_BASE + (w << 14);
    uint8_t pipe = static_cast<uint8_t>(w & 1);
    push_single(trace,
                make_load(trace, alloc, "evict_auto_w" + std::to_string(w),
                          pipe, va, 0, LoadSize::DWORD, false, 31 + w),
                /*expected_l2_reqs=*/1);
  }

  return trace;
}

} // namespace mbmb
