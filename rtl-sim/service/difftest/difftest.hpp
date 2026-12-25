/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/difftest/ref/port.hpp"
#include "service/difftest/ref/ref.hpp"
#include "service/difftest/types.hpp"

#include <cstddef>
#include <cstdint>
#include <deque>

class DiffTest {
public:
  explicit DiffTest(const difftest::RefConfig &config) : ref(config, port) {}
  // The reference keeps callbacks bound to this instance's port.
  DiffTest(const DiffTest &) = delete;
  DiffTest &operator=(const DiffTest &) = delete;

  void reset(uint64_t reset_pc, const difftest::ArchState &initial);
  bool initialized() const { return ready; }
  void set_inputs(const difftest::ExternalInputs &inputs) {
    ref.set_inputs(inputs);
  }

  // Borrow width ordered ROB slots and the aligned post-commit state.
  // A trap is a separate boundary with no valid slots; width may be zero.
  void check(const difftest::InstrCommit *commits, std::size_t width,
             const difftest::ArchEvent &event,
             const difftest::ArchState &after);

  // RAM stores arrive independently, in commit order. MMIO is serialized:
  // supply its response immediately before the corresponding check.
  void on_store(const difftest::StoreEvent &store);
  void on_mmio(const difftest::MmioAccess &access);
  void finish() const;

private:
  void step_ref();
  void match_stores();

  RefPort port;
  Ref ref;
  std::deque<difftest::StoreEvent> dut_stores;
  std::deque<difftest::StoreEvent> ref_stores;
  uint64_t steps = 0;
  bool ready = false;
};
