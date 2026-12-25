/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/difftest/types.hpp"

#include <cstddef>
#include <cstdint>
#include <optional>

namespace difftest {

// Diagnostic context for one event or the end of a group.
struct Comparator {
  uint64_t step;
  uint64_t pc;
  std::optional<uint32_t> insn{};
  std::optional<std::size_t> slot{};

  void compare_pc(uint64_t expected) const { check("pc", pc, expected); }
  void compare_trap(const ArchEvent &event, const ArchState &ref) const;
  static void compare_store(const StoreEvent &dut, const StoreEvent &ref);
  void compare_state(const ArchState &dut, const ArchState &ref) const;

private:
  void check(const char *name, uint64_t actual, uint64_t expected,
             int index = -1) const;
};

} // namespace difftest
