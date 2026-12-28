/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/difftest/difftest.hpp"

using namespace difftest;

Comparator DiffTest::check_event(const TraceEvent &event) {
  const auto &exec = event.execution;
  Comparator compare{++steps, exec.pc, exec.insn};
  compare.check("pc", exec.pc, ref.pc());
  compare.check("mode", exec.mode, ref.privilege());

  port.begin_step(event.memory.mmio);
  ref.step();
  const auto &observed = port.finish_step(steps, exec.pc);
  compare.compare_trap(event.trap, observed.trap);
  compare.check("next pc", exec.next_pc, ref.pc());
  compare.compare_stores(event.memory.stores, observed.stores);

  if (!event.trap && options.instruction)
    compare.compare_observation("instruction", exec.insn, ref.instruction());
  compare.compare_writes(event.writes, ref, options.csr);
  return compare;
}
