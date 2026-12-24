/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/difftest/difftest.hpp"

#include "service/difftest/comparator.hpp"
#include "session/options.hpp"

namespace {
bool enabled = false;
} // namespace

void register_difftest_options(OptionSet &options) {
  options.add("difftest", &enabled,
              "check each architectural step against RVISS");
}

std::unique_ptr<DiffTest> create_difftest(const Memory &memory) {
  return enabled ? std::make_unique<DiffTest>(memory) : nullptr;
}

void DiffTest::reset(uint64_t reset_pc, const IsaState &dut) {
  ref.reset(reset_pc);
  steps = 0;
  DiffEvent reset{reset_pc, {}, {}};
  difftest::compare(steps, reset, reset, dut, ref.get_state());
}

void DiffTest::check(DiffInputs inputs, const DiffEvent &event,
                     const IsaState &dut) {
  auto expected = ref.step(inputs, event.access);
  difftest::compare(++steps, event, expected, dut, ref.get_state());
}
