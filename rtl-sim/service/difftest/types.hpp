/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/difftest/csr.hpp"

#include <array>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <vector>

namespace difftest {

// State at the start of the event, plus the architectural successor PC.
// Interrupts and failed instruction fetches need no instruction encoding.
struct Execution {
  uint64_t pc;
  uint64_t next_pc;
  uint64_t mode;
  std::optional<uint32_t> insn{}; // Raw encoding, zero-extended for RVC.
};

struct Trap {
  uint64_t epc;
  uint64_t cause; // RV64 xcause, including the interrupt bit.
};

struct RegisterWrite {
  uint8_t index;
  uint64_t value;
};

struct CsrWrite {
  uint16_t addr;
  uint64_t value;
};

// RV64GC writes at most one GPR and one FPR per event. Report writes even
// when the value is unchanged. Writes to x0 are discarded; f0 is writable.
struct RegisterWrites {
  std::optional<RegisterWrite> gpr;
  std::optional<RegisterWrite> fpr;
  std::vector<CsrWrite> csr; // Also includes implicit and input-driven updates.
};

// A contiguous physical byte range, low byte first. Fragments of one
// event may arrive in any order, but must not overlap.
struct MemoryWrite {
  uint64_t addr;
  std::size_t bytes;
  uint64_t data;
};

struct MmioAccess {
  enum class Kind { READ, WRITE };
  Kind kind;
  uint64_t addr;
  std::size_t bytes;
  uint64_t data;
  bool success;
};

struct MemoryEffects {
  std::vector<MemoryWrite> stores;
  std::optional<MmioAccess> mmio{}; // Actual device response, consumed once.
};

// Exactly one architectural transition. Absence of a trap means retirement.
struct TraceEvent {
  Execution execution;
  std::optional<Trap> trap{};
  RegisterWrites writes{};
  MemoryEffects memory{};
};

// Optional full-state check at an architectural boundary.
struct ArchState {
  std::optional<uint64_t> pc;
  uint64_t priv;
  std::array<uint64_t, 32> gpr;
  std::array<uint64_t, 32> fpr;
  CsrState csr;
};

// Sampled before the associated arbitration point. Pending bits written by
// software are part of the hart state, not external interrupt lines.
struct ExternalInputs {
  uint64_t time;
  bool msip;
  bool mtip;
  bool meip;
  bool seip;
};

} // namespace difftest
