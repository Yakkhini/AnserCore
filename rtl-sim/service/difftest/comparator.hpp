/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/difftest/types.hpp"

#include <cstdint>
#include <optional>
#include <vector>

class Ref;

namespace difftest {

// One bit per CSR bit to check. A zero mask skips that CSR without
// changing its value in either machine.
struct CompareOptions {
  CsrState csr = default_csr_masks();
  // Require an independent instruction encoding from the REF when enabled.
  bool instruction = false;
  // Count retirements and traps. Zero disables periodic snapshots.
  uint32_t full_interval = 0;

private:
  static CsrState default_csr_masks();
};

// Diagnostics for one architectural event or the reset state.
struct Comparator {
  uint64_t step;
  uint64_t pc;
  std::optional<uint32_t> insn{};

  void check(const char *name, uint64_t actual, uint64_t expected,
             int index = -1) const;
  void compare_trap(const std::optional<Trap> &dut,
                    const std::optional<Trap> &ref) const;
  void compare_observation(const char *name, std::optional<uint32_t> dut,
                           std::optional<uint32_t> ref) const;
  void compare_stores(const std::vector<MemoryWrite> &dut,
                      const std::vector<MemoryWrite> &ref) const;
  void compare_writes(const RegisterWrites &writes, const Ref &ref,
                      const CsrState &masks) const;
  void compare_state(const ArchState &dut, const ArchState &ref,
                     const CsrState &masks) const;
};

} // namespace difftest
