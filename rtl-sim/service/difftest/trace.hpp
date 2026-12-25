/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/data_access.hpp"
#include "model/hart_inputs.hpp"
#include "model/isa_state.hpp"

#include <cstdint>
#include <optional>

// RVVI-TRACE subset. Valid slots arrive in program order; no source sequence
// number is available on the synchronous SoftBackend path.
struct TraceSlot {
  bool valid;
  uint64_t pc_rdata;
  uint64_t pc_wdata;
  std::optional<uint32_t> insn; // Absent for interrupt entry or a fetch fault.
  bool trap;

  // A trap ends the group, so the target privilege and cause are still visible.
  StepEvent event(const IsaState &after) const {
    if (!trap)
      return StepEvent::RETIRED;
    uint64_t cause = after.priv == 3 ? after.mcause : after.scause;
    return cause >> 63 ? StepEvent::INTERRUPT : StepEvent::EXCEPTION;
  }
};

struct DutSample {
  TraceSlot trace;
  HartInputs inputs;
  DataAccess access;
};

// One side's observed effects, independent of the source of the observation.
struct HartEvent {
  uint64_t pc;
  uint64_t next_pc;
  StepEvent event;
  DataAccess access;
};
