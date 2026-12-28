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

  uint64_t event_count() const { return steps; }

  void set_inputs(const difftest::ExternalInputs &inputs) {
    ref.set_inputs(inputs);
  }

  // Read the post-state synchronously, only at scheduled event boundaries.
  // For multiple retirements, supply the state just after this event.
  // A failed check stops the run; the reference may already have advanced.
  template <typename Snapshot>
  void check(const difftest::TraceEvent &event, Snapshot snapshot) {
    auto compare = check_event(event);
    if (options.full_interval && steps % options.full_interval == 0)
      compare.compare_state(snapshot(), ref.get_state(), options.csr);
  }

private:
  difftest::Comparator check_event(const difftest::TraceEvent &event);

  RefPort port;
  Ref ref;
  difftest::CompareOptions options;
  uint64_t steps = 0;
};
