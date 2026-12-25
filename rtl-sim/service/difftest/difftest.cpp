/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/difftest/difftest.hpp"

#include "service/difftest/comparator.hpp"
#include "session/options.hpp"

#include <stdexcept>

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
  events = 0;
  difftest::Comparator{events, reset_pc, {}}.compare_state(dut,
                                                           ref.get_state());
}

const HartEvent &DiffTest::step_ref(const HartInputs &inputs,
                                    const DataAccess &access) {
  port.begin_step(access);
  ref.set_inputs(inputs);
  ref.step();
  return port.finish_step();
}

void DiffTest::check(const DutSample &sample, const IsaState &after) {
  const auto &trace = sample.trace;
  if (!trace.valid)
    return;
  HartEvent dut{trace.pc_rdata, trace.pc_wdata, trace.event(after),
                sample.access};
  difftest::Comparator compare{++events, dut.pc, trace.insn};
  compare.compare_event(dut, step_ref(sample.inputs, sample.access));
  compare.compare_state(after, ref.get_state());
}

void DiffTest::check_wait(const HartInputs &inputs, const IsaState &dut) {
  difftest::Comparator compare{events, dut.pc, {}};
  compare.compare_event({dut.pc, dut.pc, StepEvent::WAITING, {}},
                        step_ref(inputs, {}));
  compare.compare_state(dut, ref.get_state());
}
