/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "bench.hpp"

#include "VMemBlock.h"
#include "verilated.h"
#include "verilated_fst_c.h"

#include <array>
#include <cstdint>
#include <deque>
#include <filesystem>
#include <iomanip>
#include <iostream>
#include <memory>
#include <optional>
#include <vector>

namespace mbmb {
namespace {

constexpr uint8_t CHI_REQ_READ_SHARED = 0x04;
constexpr uint8_t CHI_REQ_READ_UNIQUE = 0x10;
constexpr uint8_t CHI_EVT_EVICT = 0x00;
constexpr uint8_t CHI_RSP_COMP = 0x01;
constexpr uint8_t CHI_RSP_COMP_DBID = 0x03;
constexpr uint8_t CHI_DAT_COMP_DATA = 0x00;
constexpr uint8_t CHI_RESP_SC = 0x01;
constexpr uint8_t CHI_RESP_NO_ERR = 0x00;
constexpr uint8_t CHI_NODE_L2 = 0;
constexpr uint8_t CHI_NODE_DCACHE = 2;

void set_wide100(VlWide<4> &dst, uint64_t val) {
  dst[0] = static_cast<uint32_t>(val & 0xFFFFFFFFULL);
  dst[1] = static_cast<uint32_t>((val >> 32) & 0xFFFFFFFFULL);
  dst[2] = 0;
  dst[3] = 0;
}

uint64_t get_wide100(const VlWide<4> &src) {
  return static_cast<uint64_t>(src[0]) | (static_cast<uint64_t>(src[1]) << 32);
}

void set_wide256_half(VlWide<8> &dst,
                      const std::array<uint8_t, CACHELINE_BYTES> &line,
                      bool high_half) {
  unsigned base = high_half ? 32U : 0U;
  for (unsigned w = 0; w < 8; ++w) {
    uint32_t word = 0;
    for (unsigned b = 0; b < 4; ++b) {
      word |= static_cast<uint32_t>(line[base + w * 4 + b]) << (b * 8);
    }
    dst[w] = word;
  }
}

struct PendingDatBeat {
  uint64_t ready_cycle = 0;
  uint8_t txn_id = 0;
  uint8_t db_id = 0;
  uint8_t resp = CHI_RESP_SC;
  bool data_id = false;
  bool trace_tag = false;
  std::array<uint8_t, CACHELINE_BYTES> line{};
};

struct PendingRsp {
  uint64_t ready_cycle = 0;
  uint8_t txn_id = 0;
  uint8_t db_id = 0;
  uint8_t opcode = CHI_RSP_COMP;
  bool trace_tag = false;
};

struct DtlbRespState {
  uint64_t ppn = 0;
  bool hit = false;
  bool page_fault = false;
  bool access_fault = false;
};

struct WritebackEvent {
  uint64_t cycle = 0;
  uint8_t pipe = 0;
  uint64_t data = 0;
  uint64_t rob_idx = 0;
  uint64_t prd_idx = 0;
  bool rf_write_enable = false;
};

class MemBlockHarness {
public:
  MemBlockHarness(const TraceBundle &trace, const SimConfig &cfg)
      : trace_(trace), cfg_(cfg), ctx_(std::make_unique<VerilatedContext>()),
        dut_(std::make_unique<VMemBlock>(ctx_.get())) {
    if (cfg_.dump_trace) {
      ctx_->traceEverOn(true);
      std::filesystem::path p(cfg_.trace_path);
      if (p.has_parent_path()) {
        std::filesystem::create_directories(p.parent_path());
      }
      tfp_ = std::make_unique<VerilatedFstC>();
      dut_->trace(tfp_.get(), 99);
      tfp_->open(cfg_.trace_path.c_str());
    }
    init_inputs();
  }

  ~MemBlockHarness() {
    if (tfp_) {
      tfp_->close();
    }
  }

  void reset(unsigned cycles = 5) {
    dut_->reset = 1;
    for (unsigned i = 0; i < cycles; ++i) {
      step_cycle();
    }
    dut_->reset = 0;
    step_cycle();
  }

  bool execute_op(const LoadOp &op) {
    wb_events_.clear();
    uint64_t l2_reqs_before = l2_req_count_;
    uint64_t refills_before = refill_wakeup_count_;

    // Drive issue on the selected load pipeline until handshake fires.
    bool fired = false;
    uint64_t wait_guard = 0;
    while (!fired) {
      drive_issue(op, true);
      dut_->eval();
      bool ready = (op.pipe == 0) ? dut_->io_loadIssue_0_ready
                                  : dut_->io_loadIssue_1_ready;
      fired = ready;
      step_cycle();
      if (++wait_guard > 200) {
        std::cerr << "[FAIL] " << op.name
                  << ": timed out waiting for loadIssue ready\n";
        return false;
      }
    }
    drive_issue(op, false);

    // Wait for S1 and S2 to complete (2 additional cycles after S0 fire).
    step_cycle(); // S1
    step_cycle(); // S2

    if (op.expect_tlb_miss || op.expect_tlb_fault) {
      // Wait a few extra cycles to ensure no spurious L2 request or writeback.
      for (unsigned i = 0; i < 4; ++i) {
        step_cycle();
      }
      if (!wb_events_.empty()) {
        std::cerr << "[FAIL] " << op.name
                  << ": unexpected writeback on TLB miss/fault\n";
        return false;
      }
      if (l2_req_count_ != l2_reqs_before) {
        std::cerr
            << "[FAIL] " << op.name
            << ": unexpected L2 request on TLB miss/fault (s1_kill failed)\n";
        return false;
      }
      std::cout << "[PASS] " << op.name << " (killed in S1 as expected)\n";
      return true;
    }

    if (op.expect_cache_miss) {
      if (!wb_events_.empty()) {
        std::cerr << "[FAIL] " << op.name
                  << ": unexpected writeback on expected cold cache miss\n";
        return false;
      }
      if (op.wait_refill_after) {
        uint64_t guard = 0;
        while (refill_wakeup_count_ == refills_before) {
          step_cycle();
          if (++guard > 200) {
            std::cerr << "[FAIL] " << op.name
                      << ": timed out waiting for DCache refillWakeup\n";
            return false;
          }
        }
        // Let refill installation settle for one cycle before next lookup.
        step_cycle();
      }
      if (l2_req_count_ == l2_reqs_before) {
        std::cerr << "[FAIL] " << op.name
                  << ": expected L2 ReadShared request on cold miss\n";
        return false;
      }
      std::cout << "[PASS] " << op.name << " (miss -> L2 refill completed)\n";
      return true;
    }

    // Expected DCache hit: verify exact writeback payload on the right pipe.
    if (wb_events_.size() != 1) {
      std::cerr << "[FAIL] " << op.name << ": expected 1 writeback, got "
                << wb_events_.size() << "\n";
      return false;
    }
    const auto &wb = wb_events_.front();
    if (wb.pipe != op.pipe || wb.data != op.expected_data ||
        wb.rob_idx != op.rob_idx || wb.prd_idx != op.prd_idx ||
        wb.rf_write_enable != op.rf_write_enable) {
      std::cerr << "[FAIL] " << op.name << ": writeback mismatch\n"
                << "  expected: pipe=" << static_cast<int>(op.pipe)
                << " data=0x" << std::hex << std::setw(16) << std::setfill('0')
                << op.expected_data << std::dec << " rob=" << op.rob_idx
                << " prd=" << op.prd_idx << " rfWen=" << op.rf_write_enable
                << "\n"
                << "  actual:   pipe=" << static_cast<int>(wb.pipe)
                << " data=0x" << std::hex << std::setw(16) << std::setfill('0')
                << wb.data << std::dec << " rob=" << wb.rob_idx
                << " prd=" << wb.prd_idx << " rfWen=" << wb.rf_write_enable
                << "\n";
      return false;
    }

    std::cout << "[PASS] " << op.name << " data=0x" << std::hex << std::setw(16)
              << std::setfill('0') << wb.data << std::dec << "\n";
    return true;
  }

  void print_stats() const {
    std::cout << "\nSummary: cycles=" << cycle_ << " l2_reqs=" << l2_req_count_
              << " l2_evicts=" << l2_evt_count_
              << " l2_compacks=" << l2_compack_count_
              << " refill_wakeups=" << refill_wakeup_count_ << "\n";
  }

private:
  void init_inputs() {
    dut_->clock = 0;
    dut_->reset = 0;

    dut_->io_loadIssue_0_valid = 0;
    dut_->io_loadIssue_1_valid = 0;
    dut_->io_loadWB_0_ready = 1;
    dut_->io_loadWB_1_ready = 1;

    dut_->io_dtlb_0_resp_ppn = 0;
    dut_->io_dtlb_0_resp_hit = 0;
    dut_->io_dtlb_0_resp_pageFault = 0;
    dut_->io_dtlb_0_resp_accessFault = 0;
    dut_->io_dtlb_1_resp_ppn = 0;
    dut_->io_dtlb_1_resp_hit = 0;
    dut_->io_dtlb_1_resp_pageFault = 0;
    dut_->io_dtlb_1_resp_accessFault = 0;

    dut_->io_l2_req_ready = 1;
    dut_->io_l2_evt_ready = 1;
    dut_->io_l2_txRsp_ready = 1;
    dut_->io_l2_txDat_ready = 1;
    dut_->io_l2_rxRsp_valid = 0;
    dut_->io_l2_rxDat_valid = 0;
    dut_->io_l2_rxSnp_valid = 0;

    dut_->io_refillWakeup_ready = 1;
    dut_->io_loadReplay_ready = 1;
  }

  void drive_issue(const LoadOp &op, bool valid) {
    uint64_t pc_shifted = (op.pc >> 1) & ((1ULL << 47) - 1);
    uint16_t imm12 = static_cast<uint16_t>(op.imm) & 0xFFFU;
    if (op.pipe == 0) {
      dut_->io_loadIssue_0_valid = valid ? 1 : 0;
      dut_->io_loadIssue_0_bits_pc = pc_shifted;
      dut_->io_loadIssue_0_bits_src = op.src;
      dut_->io_loadIssue_0_bits_imm = imm12;
      dut_->io_loadIssue_0_bits_signed = op.signed_ext ? 1 : 0;
      dut_->io_loadIssue_0_bits_size = static_cast<uint8_t>(op.size);
      set_wide100(dut_->io_loadIssue_0_bits_robIdx, op.rob_idx);
      set_wide100(dut_->io_loadIssue_0_bits_prdIdx, op.prd_idx);
      dut_->io_loadIssue_0_bits_rfWriteEnable = op.rf_write_enable ? 1 : 0;
    } else {
      dut_->io_loadIssue_1_valid = valid ? 1 : 0;
      dut_->io_loadIssue_1_bits_pc = pc_shifted;
      dut_->io_loadIssue_1_bits_src = op.src;
      dut_->io_loadIssue_1_bits_imm = imm12;
      dut_->io_loadIssue_1_bits_signed = op.signed_ext ? 1 : 0;
      dut_->io_loadIssue_1_bits_size = static_cast<uint8_t>(op.size);
      set_wide100(dut_->io_loadIssue_1_bits_robIdx, op.rob_idx);
      set_wide100(dut_->io_loadIssue_1_bits_prdIdx, op.prd_idx);
      dut_->io_loadIssue_1_bits_rfWriteEnable = op.rf_write_enable ? 1 : 0;
    }
  }

  DtlbRespState lookup_dtlb(uint64_t vpn) const {
    DtlbRespState resp{};
    auto it = trace_.page_table.find(vpn);
    if (it != trace_.page_table.end()) {
      resp.ppn = it->second.ppn;
      resp.hit = true;
      resp.page_fault = it->second.page_fault;
      resp.access_fault = it->second.access_fault;
    }
    return resp;
  }

  void sample_before_posedge() {
    if (dut_->reset) {
      return;
    }

    // 1. Sample DTLB requests (1-cycle latency; idle cycles hold last resp).
    if (dut_->io_dtlb_0_req_valid) {
      dtlb_resp_[0] = lookup_dtlb(dut_->io_dtlb_0_req_bits_vpn);
    }
    if (dut_->io_dtlb_1_req_valid) {
      dtlb_resp_[1] = lookup_dtlb(dut_->io_dtlb_1_req_bits_vpn);
    }

    // 2. Sample Compact-CHI L2 REQ channel (ReadShared / ReadUnique).
    if (dut_->io_l2_req_valid && dut_->io_l2_req_ready) {
      ++l2_req_count_;
      uint8_t opcode = dut_->io_l2_req_bits_opcode;
      uint8_t txn_id = dut_->io_l2_req_bits_txnID;
      uint64_t line_addr =
          dut_->io_l2_req_bits_addr & ~uint64_t{CACHELINE_BYTES - 1};
      bool trace_tag = dut_->io_l2_req_bits_traceTag != 0;

      if (opcode == CHI_REQ_READ_SHARED || opcode == CHI_REQ_READ_UNIQUE) {
        std::array<uint8_t, CACHELINE_BYTES> line{};
        auto it = trace_.memory.find(line_addr);
        if (it != trace_.memory.end()) {
          line = it->second;
        }
        uint8_t db_id = static_cast<uint8_t>((next_db_id_++) & 0xFFU);
        PendingDatBeat b0{cycle_ + 2, txn_id,    db_id, CHI_RESP_SC,
                          false,      trace_tag, line};
        PendingDatBeat b1{cycle_ + 3, txn_id,    db_id, CHI_RESP_SC,
                          true,       trace_tag, line};
        pending_dat_.push_back(b0);
        pending_dat_.push_back(b1);
      }
    }

    // 3. Sample Compact-CHI L2 EVT channel (Evict / WriteBackFull).
    if (dut_->io_l2_evt_valid && dut_->io_l2_evt_ready) {
      ++l2_evt_count_;
      uint8_t opcode = dut_->io_l2_evt_bits_opcode;
      uint8_t txn_id = dut_->io_l2_evt_bits_txnID;
      bool trace_tag = dut_->io_l2_evt_bits_traceTag != 0;
      uint8_t db_id = static_cast<uint8_t>((next_db_id_++) & 0xFFU);
      uint8_t rsp_op =
          (opcode == CHI_EVT_EVICT) ? CHI_RSP_COMP : CHI_RSP_COMP_DBID;
      pending_rsp_.push_back({cycle_ + 1, txn_id, db_id, rsp_op, trace_tag});
    }

    // 4. Consume already-accepted rxDat / rxRsp beats.
    if (dut_->io_l2_rxDat_valid && dut_->io_l2_rxDat_ready &&
        !pending_dat_.empty()) {
      pending_dat_.pop_front();
    }
    if (dut_->io_l2_rxRsp_valid && dut_->io_l2_rxRsp_ready &&
        !pending_rsp_.empty()) {
      pending_rsp_.pop_front();
    }

    // 5. Track CompAck and refillWakeup.
    if (dut_->io_l2_txRsp_valid && dut_->io_l2_txRsp_ready) {
      ++l2_compack_count_;
    }
    if (dut_->io_refillWakeup_valid && dut_->io_refillWakeup_ready) {
      ++refill_wakeup_count_;
    }

    // 6. Capture load write-backs on both pipes.
    if (dut_->io_loadWB_0_valid && dut_->io_loadWB_0_ready) {
      wb_events_.push_back({cycle_, 0, dut_->io_loadWB_0_bits_data,
                            get_wide100(dut_->io_loadWB_0_bits_robIdx),
                            get_wide100(dut_->io_loadWB_0_bits_prdIdx),
                            dut_->io_loadWB_0_bits_rfWriteEnable != 0});
    }
    if (dut_->io_loadWB_1_valid && dut_->io_loadWB_1_ready) {
      wb_events_.push_back({cycle_, 1, dut_->io_loadWB_1_bits_data,
                            get_wide100(dut_->io_loadWB_1_bits_robIdx),
                            get_wide100(dut_->io_loadWB_1_bits_prdIdx),
                            dut_->io_loadWB_1_bits_rfWriteEnable != 0});
    }
  }

  void drive_registered_responses() {
    dut_->io_dtlb_0_resp_ppn = dtlb_resp_[0].ppn;
    dut_->io_dtlb_0_resp_hit = dtlb_resp_[0].hit ? 1 : 0;
    dut_->io_dtlb_0_resp_pageFault = dtlb_resp_[0].page_fault ? 1 : 0;
    dut_->io_dtlb_0_resp_accessFault = dtlb_resp_[0].access_fault ? 1 : 0;

    dut_->io_dtlb_1_resp_ppn = dtlb_resp_[1].ppn;
    dut_->io_dtlb_1_resp_hit = dtlb_resp_[1].hit ? 1 : 0;
    dut_->io_dtlb_1_resp_pageFault = dtlb_resp_[1].page_fault ? 1 : 0;
    dut_->io_dtlb_1_resp_accessFault = dtlb_resp_[1].access_fault ? 1 : 0;

    if (!pending_dat_.empty() && pending_dat_.front().ready_cycle <= cycle_) {
      const auto &b = pending_dat_.front();
      dut_->io_l2_rxDat_valid = 1;
      dut_->io_l2_rxDat_bits_txnID = b.txn_id;
      dut_->io_l2_rxDat_bits_srcID = CHI_NODE_L2;
      dut_->io_l2_rxDat_bits_tgtID = CHI_NODE_DCACHE;
      dut_->io_l2_rxDat_bits_opcode = CHI_DAT_COMP_DATA;
      dut_->io_l2_rxDat_bits_dbID = b.db_id;
      dut_->io_l2_rxDat_bits_respErr = CHI_RESP_NO_ERR;
      dut_->io_l2_rxDat_bits_resp = b.resp;
      dut_->io_l2_rxDat_bits_dataSource = 0;
      dut_->io_l2_rxDat_bits_cBusy = 0;
      dut_->io_l2_rxDat_bits_dataID = b.data_id ? 1 : 0;
      set_wide256_half(dut_->io_l2_rxDat_bits_data, b.line, b.data_id);
      dut_->io_l2_rxDat_bits_traceTag = b.trace_tag ? 1 : 0;
    } else {
      dut_->io_l2_rxDat_valid = 0;
    }

    if (!pending_rsp_.empty() && pending_rsp_.front().ready_cycle <= cycle_) {
      const auto &r = pending_rsp_.front();
      dut_->io_l2_rxRsp_valid = 1;
      dut_->io_l2_rxRsp_bits_txnID = r.txn_id;
      dut_->io_l2_rxRsp_bits_srcID = CHI_NODE_L2;
      dut_->io_l2_rxRsp_bits_tgtID = CHI_NODE_DCACHE;
      dut_->io_l2_rxRsp_bits_opcode = r.opcode;
      dut_->io_l2_rxRsp_bits_dbID = r.db_id;
      dut_->io_l2_rxRsp_bits_respErr = CHI_RESP_NO_ERR;
      dut_->io_l2_rxRsp_bits_resp = 0;
      dut_->io_l2_rxRsp_bits_cBusy = 0;
      dut_->io_l2_rxRsp_bits_traceTag = r.trace_tag ? 1 : 0;
    } else {
      dut_->io_l2_rxRsp_valid = 0;
    }
  }

  void step_cycle() {
    dut_->eval();
    sample_before_posedge();

    dut_->clock = 1;
    dut_->eval();
    if (tfp_) {
      tfp_->dump(sim_time_++);
    }

    dut_->clock = 0;
    ++cycle_;
    drive_registered_responses();
    dut_->eval();
    if (tfp_) {
      tfp_->dump(sim_time_++);
    }
  }

  const TraceBundle &trace_;
  SimConfig cfg_;
  std::unique_ptr<VerilatedContext> ctx_;
  std::unique_ptr<VMemBlock> dut_;
  std::unique_ptr<VerilatedFstC> tfp_;

  uint64_t cycle_ = 0;
  uint64_t sim_time_ = 0;
  uint64_t l2_req_count_ = 0;
  uint64_t l2_evt_count_ = 0;
  uint64_t l2_compack_count_ = 0;
  uint64_t refill_wakeup_count_ = 0;
  unsigned next_db_id_ = 1;

  std::array<DtlbRespState, 2> dtlb_resp_{};
  std::deque<PendingDatBeat> pending_dat_;
  std::deque<PendingRsp> pending_rsp_;
  std::vector<WritebackEvent> wb_events_;
};

} // namespace

int run_simulation(const TraceBundle &trace, const SimConfig &cfg) {
  MemBlockHarness harness(trace, cfg);
  harness.reset();

  unsigned passed = 0;
  unsigned failed = 0;
  for (const auto &op : trace.ops) {
    if (harness.execute_op(op)) {
      ++passed;
    } else {
      ++failed;
    }
  }

  harness.print_stats();
  std::cout << "Tests: " << passed << " passed, " << failed << " failed\n";
  return failed == 0 ? 0 : 1;
}

} // namespace mbmb
