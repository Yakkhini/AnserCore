/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/hart.hpp"
#include "model/backend/port.hpp"
#include "model/backend/types.hpp"
#include "model/isa_state.hpp"

// One hart. Each accepted step clocks the devices once, even on a trap.
class SoftBackend {
public:
  SoftBackend(backend::HartPort port, uint64_t reset_pc);

  // Reset only this hart, preserving RAM and device state.
  void reset(uint64_t reset_pc);
  StepResult step(const StepRequest &req);

  // The inputs seen by the last step, before any of its MMIO side effects.
  backend::HartInputs last_inputs() const { return hart.inputs; }
  IsaState isa_state() const;
  MMUControl mmu_control() const { return hart.mmu_control(); }
  MMUContext mmu_context() const { return hart.mmu_context(); }

private:
  backend::HartState hart;
  backend::HartPort port;
};
