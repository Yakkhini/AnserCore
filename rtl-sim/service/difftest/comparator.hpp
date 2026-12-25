/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/difftest/trace.hpp"

#include <cstdint>
#include <optional>

namespace difftest {

// Diagnostic context for one event or the end of a group.
struct Comparator {
  uint64_t step;
  uint64_t pc;
  std::optional<uint32_t> insn;

  void compare_event(const HartEvent &dut, const HartEvent &ref) const;
  void compare_state(const IsaState &dut, const IsaState &ref) const;

private:
  void check(const char *name, uint64_t actual, uint64_t expected,
             int index = -1) const;
};

} // namespace difftest
