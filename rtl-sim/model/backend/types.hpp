/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/isa_state.hpp"
#include "model/mmu/types.hpp"

#include <array>
#include <cstdint>
#include <optional>

// One outcome per hart step. A trap or a WFI wait does not retire an
// instruction.
enum class StepEvent { RETIRED, EXCEPTION, INTERRUPT, WAITING };

struct StepRequest {
  uint64_t pc = 0;
  uint32_t inst = 0; // Raw encoding; only the low half is valid for RVC.
  MMUFault fetch_fault = MMUFault::NONE;
  // Defaults to the current PC; override for a fault on the second halfword.
  std::optional<uint64_t> fault_addr{};
};

struct StepResult {
  uint64_t next_pc; // Architectural PC after exceptions and interrupts.
  // Branch, jump or xRET target. A not-taken branch
  // still reports its target. Instructions without a target report zero.
  uint64_t branch_target;
  bool taken;
  StepEvent event;
  bool sleeping;    // WFI retired; hold the next frontend slot until wakeup.
  bool flush;       // Refetch even if the predicted PC was correct.
  bool refresh_mmu; // The previous MMU control snapshot may be stale.
  bool fencei;
  bool mmio;

  // Retired instruction effects. Read destination values before the next
  // step or reset. CSR writes name the addressed register before aliasing.
  std::optional<uint8_t> gpr_write;
  std::optional<uint8_t> fpr_write;
  std::optional<uint16_t> csr_write;
  bool status_changed;
  bool fcsr_changed;
};

// Packed CSR snapshot for the frontend.
struct MMUControl {
  PrivilegeMode privilege;
  uint64_t mstatus;
  uint64_t satp;
  std::array<uint64_t, MMUParams::PMP_ENTRIES / 8> pmpcfg;
  std::array<uint64_t, MMUParams::PMP_ENTRIES> pmpaddr;
};
