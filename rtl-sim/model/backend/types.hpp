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

struct StepRequest {
  uint64_t pc = 0;
  uint32_t inst = 0; // Raw encoding; only the low half is valid for RVC.
  MMUFault fetch_fault = MMUFault::NONE;
  // Defaults to the current PC; override for a fault on the second halfword.
  std::optional<uint64_t> fault_addr{};
};

struct StepResult {
  uint64_t next_pc; // Architectural PC after exceptions and interrupts.
  // Branch, jump or xRET target before interrupts. A not-taken branch
  // still reports its target. Instructions without a target report zero.
  uint64_t branch_target;
  bool taken;
  bool retired; // An interrupt after retirement does not undo the instruction.
  bool flush;   // Refetch even if the predicted PC was correct.
  bool fencei;
  bool mmio;
};

// Packed CSR snapshot for the frontend. context() decodes a saved snapshot.
struct MMUControl {
  PrivilegeMode privilege;
  uint64_t mstatus;
  uint64_t satp;
  std::array<uint64_t, MMUParams::PMP_ENTRIES / 8> pmpcfg;
  std::array<uint64_t, MMUParams::PMP_ENTRIES> pmpaddr;

  MMUContext context() const;
};
