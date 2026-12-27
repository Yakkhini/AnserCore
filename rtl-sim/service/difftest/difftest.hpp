/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/difftest/comparator.hpp"
#include "service/difftest/ref/port.hpp"
#include "service/difftest/ref/ref.hpp"
#include "service/difftest/types.hpp"

#include <cstdint>

class DiffTest {
public:
  explicit DiffTest(const difftest::RefConfig &config,
                    const difftest::CompareOptions &options = {})
      : ref(config, port), options(options) {}
  // The reference keeps callbacks bound to this instance's port.
  DiffTest(const DiffTest &) = delete;
  DiffTest &operator=(const DiffTest &) = delete;

  void reset(uint64_t reset_pc, const difftest::ArchState &initial);
  bool initialized() const { return ready; }
  void set_inputs(const difftest::ExternalInputs &inputs) {
    ref.set_inputs(inputs);
  }

  // Query before collecting the next event's post-state. Count retirements
  // and traps, never idle cycles or the reset snapshot.
  bool needs_snapshot() const {
    return options.full_interval && (steps + 1) % options.full_interval == 0;
  }

  // Always check the event. A snapshot adds a full check at the same boundary.
  void check(const difftest::TraceEvent &event,
             const difftest::ArchState *after = nullptr);

private:
  RefPort port;
  Ref ref;
  difftest::CompareOptions options;
  uint64_t steps = 0;
  bool ready = false;
};
