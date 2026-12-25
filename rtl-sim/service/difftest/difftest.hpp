/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/difftest/ref/ref.hpp"

class OptionSet;

class DiffTest {
public:
  explicit DiffTest(const Memory &memory) : ref(memory) {}

  void reset(uint64_t reset_pc, const IsaState &dut);
  // Check each hart event, including traps and WFI waits.
  // A mismatch stops the run via the caller's existing error boundary.
  void check(HartInputs inputs, const DiffEvent &event, const IsaState &dut);

private:
  Ref ref;
  uint64_t steps = 0;
};

void register_difftest_options(OptionSet &options);
std::unique_ptr<DiffTest> create_difftest(const Memory &memory);
