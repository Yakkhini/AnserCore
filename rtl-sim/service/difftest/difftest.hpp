/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/difftest/ref/port.hpp"
#include "service/difftest/ref/ref.hpp"
#include "service/difftest/trace.hpp"

#include <cstddef>
#include <cstdint>
#include <memory>

class OptionSet;

class DiffTest {
public:
  explicit DiffTest(const Memory &memory) : ref(memory, port) {}

  void reset(uint64_t reset_pc, const IsaState &dut);
  void check(const DutSample &sample, const IsaState &after);
  // Explicit WFI sleep samples only. An idle pipeline does not step the REF.
  void check_wait(const HartInputs &inputs, const IsaState &dut);

private:
  const HartEvent &step_ref(const HartInputs &inputs, const DataAccess &access);

  RefPort port;
  Ref ref;
  uint64_t events = 0; // Retirements and traps, for diagnostics only.
};

void register_difftest_options(OptionSet &options);
std::unique_ptr<DiffTest> create_difftest(const Memory &memory);
