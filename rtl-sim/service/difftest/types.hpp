/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <array>
#include <cstddef>
#include <cstdint>
#include <optional>

namespace difftest {

// Sampled before the associated arbitration point. Pending bits written by
// software are part of the hart state, not external interrupt lines.
struct ExternalInputs {
  uint64_t time;
  bool msip;
  bool mtip;
  bool meip;
  bool seip;
};

// One architectural snapshot after the entire commit group or trap.
// The next PC is optional when it is only visible at the next commit or trap.
struct ArchState {
  static constexpr unsigned PMP_ENTRIES = 16;

  std::array<uint64_t, 32> gpr;
  std::array<uint64_t, 32> fpr;
  std::optional<uint64_t> pc;
  uint64_t priv;
  uint64_t minstret;
  uint64_t mcounteren;
  uint64_t scounteren;
  uint64_t mcountinhibit;
  uint64_t menvcfg;
  uint64_t senvcfg;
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
  std::array<uint64_t, PMP_ENTRIES / 8> pmpcfg;
  std::array<uint64_t, PMP_ENTRIES> pmpaddr;
};

// Valid ROB slots are in program order. Each retires one instruction.
struct InstrCommit {
  bool valid = false;
  uint64_t pc = 0;
  std::optional<uint32_t> instr;
};

// Trap entry is a separate CSR observation, not a retired instruction.
struct ArchEvent {
  bool valid = false;
  uint64_t exception_pc = 0;
  uint64_t cause = 0; // RV64 xcause, including the interrupt bit.
};

// One committed, unmerged RAM write. Lane i addresses addr + i.
struct StoreEvent {
  uint64_t addr; // 8-byte aligned physical address.
  uint64_t data;
  uint8_t mask;

  // Split an up-to-64-bit scalar into aligned byte lanes.
  static std::size_t split_write(uint64_t pa, std::size_t bytes, uint64_t value,
                                 std::array<StoreEvent, 2> &beats) noexcept;
};

struct MmioAccess {
  enum class Kind { READ, WRITE };
  Kind kind;
  uint64_t addr;
  std::size_t bytes;
  uint64_t data;
  bool success;
};

} // namespace difftest
