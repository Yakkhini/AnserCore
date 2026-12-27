/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/difftest/difftest.hpp"

#include "service/difftest/comparator.hpp"

#include <stdexcept>
#include <string>

using namespace difftest;

void DiffTest::reset(uint64_t reset_pc, const ArchState &initial) {
  ready = false;
  ref.reset(reset_pc);
  steps = 0;
  Comparator{0, reset_pc}.compare_state(initial, ref.get_state(), options.csr);
  ready = true;
}

void DiffTest::check(const TraceEvent &event, const ArchState *after) {
  if (!ready)
    throw std::logic_error("DiffTest: check before reset");
  if (!after && needs_snapshot())
    throw std::logic_error("DiffTest: missing scheduled DUT snapshot");
  const auto &exec = event.execution;
  const auto &writes = event.writes;
  if (writes.gpr && (writes.gpr->index == 0 || writes.gpr->index >= 32))
    throw std::invalid_argument("DiffTest: invalid GPR destination");
  if (writes.fpr && writes.fpr->index >= 32)
    throw std::invalid_argument("DiffTest: invalid FPR destination");

  Comparator compare{++steps, exec.pc, exec.insn};
  compare.check("pc", exec.pc, ref.pc());
  compare.check("mode", exec.mode, ref.privilege());

  port.begin_step(event.memory.mmio);
  ref.step();
  const auto &observed = port.finish_step(steps);
  compare.compare_trap(event.trap, observed.trap);
  compare.check("next pc", exec.next_pc, ref.pc());
  compare.compare_stores(event.memory.stores, observed.stores);

  if (!event.trap && options.instruction)
    compare.compare_observation("instruction", exec.insn, ref.instruction());
  if (const auto &rd = writes.gpr)
    compare.check("x", rd->value, ref.gpr(rd->index), rd->index);
  if (const auto &rd = writes.fpr)
    compare.check("f", rd->value, ref.fpr(rd->index), rd->index);
  for (auto [addr, value] : writes.csr) {
    auto mask = options.csr.get(addr).value_or(0);
    if (!mask)
      continue;
    auto expected = ref.csr(addr);
    if (!expected)
      throw std::runtime_error("DiffTest: REF missing CSR " +
                               std::to_string(addr));
    compare.check("csr", value & mask, *expected & mask, addr);
  }
  if (after)
    compare.compare_state(*after, ref.get_state(), options.csr);
}
