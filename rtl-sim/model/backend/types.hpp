/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/mmu/types.hpp"

#include <cstdint>
#include <optional>

namespace backend {

// Sampled once before each instruction, including steps that take a trap.
struct HartInputs {
  uint64_t time;
  uint64_t device_mip;
};

} // namespace backend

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

// Packed CSR snapshot for the frontend.
struct MMUControl {
  PrivilegeMode privilege;
  uint64_t mstatus;
  uint64_t satp;
  PMPRegisters pmp;
};

// Architectural registers sampled on demand by SoftBackend::isa_state().
struct IsaState {
  uint64_t gpr[32];
  uint64_t fpr[32];
  uint64_t pc;
  uint64_t priv;
  uint64_t mstatus;
  uint64_t sstatus;
  uint64_t mepc;
  uint64_t sepc;
  uint64_t mtval;
  uint64_t stval;
  uint64_t mtvec;
  uint64_t stvec;
  uint64_t mcause;
  uint64_t scause;
  uint64_t satp;
  uint64_t mip;
  uint64_t mie;
  uint64_t mscratch;
  uint64_t sscratch;
  uint64_t mideleg;
  uint64_t medeleg;
  uint64_t fcsr;
};
